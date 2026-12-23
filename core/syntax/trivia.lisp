(defpackage #:mallet/core/syntax/trivia
  (:use #:cl)
  (:local-nicknames (#:text #:mallet/core/source/text))
  (:export #:whitespace-p #:block-comment-end #:line-comment-end #:line-comment-marker
           #:comment-placement #:escaped-text-end #:raw-package-marker #:preserved-token-name
           #:character-literal-end #:triple-quote-position
           #:pythonic-string-opening-p #:pythonic-string-end
           #:unmatched-bracket-position
           #:map-source-names #:map-adjacent-names #:source-name-occurs-p #:attached-name-p
           #:name-bounded-p #:map-bounded-words #:bounded-word-p #:blank-ranges))
(in-package #:mallet/core/syntax/trivia)

(defun whitespace-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun block-comment-end (text delimiter limit)
  (loop with depth = 1
        for position from (1+ delimiter) below (1- limit)
        for char = (char text position)
        for next = (char text (1+ position))
        do (cond
             ((and (char= char #\#) (char= next #\|))
              (incf depth)
              (incf position))
             ((and (char= char #\|) (char= next #\#))
              (decf depth)
              (incf position)
              (when (zerop depth)
                (return (1+ position)))))))

(defun line-comment-end (text start)
  (let ((newline (position #\Newline text :start start)))
    (cond
      ((null newline) (length text))
      ((char= (char text (1- newline)) #\Return) (1- newline))
      (t newline))))

(defun line-comment-marker (text start end)
  (- (or (position-if-not (lambda (char) (char= char #\;)) text :start start :end end)
         end)
     start))

(defun comment-placement (source start)
  (let ((column (nth-value 1 (text:offset-line-column source start))))
    (if (position-if-not #'whitespace-p (text:source-text source)
                         :start (- start column) :end start)
        :trailing
        :own-line)))


(defun escaped-text-end (text start end delimiter)
  (loop for index from (1+ start) below end
        for char = (char text index)
        do (cond
             ((char= char #\\) (incf index))
             ((char= char delimiter) (return (values (1+ index) t))))
        finally (return end)))

(defun raw-package-marker (text start end)
  (loop with escaped = nil
        for index from start below end
        for char = (char text index)
        do (case char
             (#\\ (incf index))
             (#\| (setf escaped (not escaped)))
             (#\: (unless escaped (return index))))))

(defun preserved-token-name (text &optional (start 0) (end (length text)))
  (with-output-to-string (out)
    (loop for index from start below end
          for char = (char text index)
          do (case char
               (#\\
                (incf index)
                (when (< index end)
                  (write-char (char text index) out)))
               (#\|)
               (otherwise (write-char char out))))))

(defun token-delimiter-p (char)
  (or (whitespace-p char) (find char "()\"';`,")))

(defun character-literal-end (text start &optional (end (length text)))
  (check-type text string)
  (or (position-if #'token-delimiter-p text :start (min end (1+ start)) :end end) end))

(defun pythonic-string-opening-p (text start &optional (end (length text)))
  "True when three double quotes in a row start at START."
  (and (<= (+ start 3) end)
       (loop for index from start below (+ start 3)
             always (char= #\" (char text index)))))

(defun pythonic-string-end (text start &optional (end (length text)))
  "The offset after the pythonic string opening at START and the number of quotes
on each side of it, or NIL when no such string opens there or it is never closed."
  (when (pythonic-string-opening-p text start end)
    (let* ((count (if (and (< (+ start 3) end) (char= #\" (char text (+ start 3)))) 4 3))
           (close (search "\"\"\"\"" text :end1 count :start2 (+ start count) :end2 end)))
      (when close
        (values (+ close count) count)))))

(defun triple-quote-position (text &optional pythonic-p)
  "The offset of the first three double quotes in a row outside a comment, or NIL.
PYTHONIC-P, called with an offset, says whether pythonic strings are read there.
Their quotes and contents are then passed over, unless one is never closed."
  (check-type text string)
  (let ((end (length text))
        (index 0)
        (in-string nil))
    (loop while (< index end)
          do (let ((char (char text index)))
               (cond
                 ((char= char #\\) (incf index 2))
                 ((char= char #\")
                  (cond
                    ((not (pythonic-string-opening-p text index end))
                     (setf in-string (not in-string))
                     (incf index))
                    ((not (and pythonic-p (funcall pythonic-p index)))
                     (return index))
                    ;; The quote closes a string and the next one opens a pythonic string.
                    (in-string
                     (unless (pythonic-string-end text (1+ index) end)
                       (return index))
                     (setf in-string nil)
                     (incf index))
                    ;; #?" reads its own text.
                    ((and (< 1 index) (string= "#?" text :start2 (- index 2) :end2 index))
                     (return index))
                    (t
                     (let ((closed (pythonic-string-end text index end)))
                       (unless closed
                         (return (triple-quote-position text)))
                       (setf index closed)))))
                 (in-string (incf index))
                 ((char= char #\;) (setf index (line-comment-end text index)))
                 ((char= char #\|) (setf index (escaped-text-end text index end char)))
                 ((and (char= char #\#) (< (1+ index) end) (char= (char text (1+ index)) #\|))
                  (setf index (or (block-comment-end text (1+ index) end) end)))
                 (t (incf index)))))))

(defun opaque-text-end (text index end pythonic-p)
  "The offset after the comment, string, escaped name, escape or character literal
that starts at INDEX, or NIL when none does."
  (let ((char (char text index))
        (next (when (< (1+ index) end) (char text (1+ index)))))
    (case char
      (#\\ (+ index 2))
      (#\; (line-comment-end text index))
      (#\# (case next
             (#\| (or (block-comment-end text (1+ index) end) end))
             (#\\ (+ index 3))))
      (#\" (or (and (funcall pythonic-p index)
                    (pythonic-string-end text index end))
               (escaped-text-end text index end char)))
      (#\| (escaped-text-end text index end char)))))

(defun unmatched-bracket-position (text brackets brackets-p pythonic-p)
  "The offset of the first of BRACKETS in TEXT that does not pair with another, or
NIL.  BRACKETS holds (ID OPEN CLOSE) entries.  BRACKETS-P and PYTHONIC-P, called with
an offset, say whether brackets and pythonic strings are read there.  Comments,
strings, escaped names and character literals are passed over."
  (let ((end (length text))
        (index 0)
        (open nil))
    (loop while (< index end)
          do (let ((char (char text index))
                   (skip (opaque-text-end text index end pythonic-p)))
               (cond
                 (skip (setf index skip))
                 (t
                  (when (funcall brackets-p index)
                    (let ((closed (find char brackets :key #'third)))
                      (cond
                        ((find char brackets :key #'second)
                         (push (cons char index) open))
                        ((null closed))
                        ((and open (eql (car (first open)) (second closed)))
                         (pop open))
                        (t
                         (return-from unmatched-bracket-position
                           (if open (cdr (first open)) index))))))
                  (incf index)))))
    ;; The outermost bracket never closed.
    (cdr (car (last open)))))

(defun name-delimiter-p (char)
  (or (token-delimiter-p char) (char= char #\:)))

(defun symbol-run-end (text start end)
  (loop with index = start
        while (< index end)
        for char = (char text index)
        do (cond
             ((name-delimiter-p char) (return index))
             ((char= char #\|) (setf index (escaped-text-end text index end char)))
             ((char= char #\\) (setf index (min end (+ index 2))))
             (t (incf index)))
        finally (return index)))

(defun map-string-literal-names (function text start end)
  (let ((value (with-output-to-string (output)
                 (loop for index from (1+ start) below end
                       for char = (char text index)
                       do (case char
                            (#\" (return))
                            (#\\
                             (incf index)
                             (when (< index end) (write-char (char text index) output)))
                            (otherwise (write-char char output)))))))
    (funcall function value)
    (loop for start = (position-if-not #'name-delimiter-p value)
            then (position-if-not #'name-delimiter-p value :start limit)
          while start
          for limit = (or (position-if #'name-delimiter-p value :start start) (length value))
          do (funcall function (subseq value start limit)))))

(defun dispatch-run (function text index end)
  (let* ((dispatch (position-if-not #'digit-char-p text :start (1+ index) :end end))
         (marker (when dispatch (char text dispatch))))
    (case marker
      (#\| (or (block-comment-end text dispatch end) end))
      (#\\
       (let* ((from (1+ dispatch))
              (limit (character-literal-end text from end)))
         (funcall function (subseq text from limit))
         limit))
      (otherwise (if dispatch (1+ dispatch) end)))))

(defun map-source-names (function text &key (start 0) (end (length text)))
  "Call FUNCTION with names in source text, including reader operands and strings, outside comments."
  (check-type function function)
  (check-type text string)
  (loop with index = start
        while (< index end)
        for char = (char text index)
        do (cond
             ((char= char #\;) (setf index (line-comment-end text index)))
             ((char= char #\")
              (let ((limit (escaped-text-end text index end char)))
                (map-string-literal-names function text index limit)
                (setf index limit)))
             ((char= char #\#)
              (setf index (dispatch-run function text index end)))
             ((char= char #\,)
              (incf index)
              (when (and (< index end) (find (char text index) "@."))
                (incf index)))
             ((name-delimiter-p char) (incf index))
             (t
              (let ((limit (symbol-run-end text index end)))
                (funcall function (preserved-token-name text index limit))
                (setf index limit))))))

(defun escaped-char-p (text index)
  "True when an odd number of backslashes comes directly before INDEX."
  (oddp (- index 1 (or (position #\\ text :end index :from-end t :test-not #'char=) -1))))

(defun adjacent-name-start (text end borders)
  "The offset where the name that ends at END starts."
  (let ((index end))
    (loop while (plusp index)
          do (let* ((previous (1- index))
                    (char (char text previous)))
               (cond
                 ((escaped-char-p text previous) (decf index 2))
                 ((char= char #\|)
                  (let ((opening (loop for bar = (position #\| text :end previous :from-end t)
                                         then (position #\| text :end bar :from-end t)
                                       while (and bar (escaped-char-p text bar))
                                       finally (return bar))))
                    (if opening (setf index opening) (return))))
                 ((or (token-delimiter-p char) (find char borders)) (return))
                 (t (decf index)))))
    index))

(defun adjacent-name-end (text start borders)
  "The offset after the name that starts at START."
  (let ((limit (length text))
        (index start))
    (loop while (< index limit)
          do (let ((char (char text index)))
               (cond
                 ((char= char #\\) (setf index (min limit (+ index 2))))
                 ((char= char #\|) (setf index (escaped-text-end text index limit char)))
                 ((or (token-delimiter-p char) (find char borders)) (return))
                 (t (incf index)))))
    index))

(defun map-adjacent-names (function text borders)
  "Call FUNCTION with each name written directly before or after one of the characters
BORDERS, escapes resolved, and with the two sides of its package marker.  Comments and
strings are not told apart from code: the file may be one that cannot be read."
  (flet ((name (start end)
           (when (< start end)
             (funcall function (preserved-token-name text start end))
             (let ((colon (raw-package-marker text start end)))
               (when colon
                 (funcall function (preserved-token-name text start colon))
                 (funcall function (preserved-token-name
                                    text (or (position #\: text :start colon :end end :test-not #'char=)
                                             end)
                                    end)))))))
    (loop for index below (length text)
          when (find (char text index) borders)
            do (name (adjacent-name-start text index borders) index)
               (name (1+ index) (adjacent-name-end text (1+ index) borders)))))

(defun name-border-p (char)
  (or (whitespace-p char) (find char "()[]{}<>«»‹›\"'`,;:#|@$!.")))

(defun bounded-word-p (name)
  "True when NAME holds no border character, so MAP-BOUNDED-WORDS yields it."
  (notany #'name-border-p name))

(defun map-bounded-words (function text)
  "Call FUNCTION with each run of TEXT between borders, strings and comments included."
  (loop for start = (position-if-not #'name-border-p text)
          then (position-if-not #'name-border-p text :start end)
        while start
        for end = (or (position-if #'name-border-p text :start start) (length text))
        do (funcall function (subseq text start end))))

(defun name-bounded-p (name text)
  "Find NAME in TEXT, ignoring case, with a border or the text edge on each side."
  (and (plusp (length name))
       (loop for start = (search name text :test #'char-equal)
               then (search name text :test #'char-equal :start2 (1+ start))
             while start
             thereis (let ((end (+ start (length name))))
                       (and (or (zerop start) (name-border-p (char text (1- start))))
                            (or (= end (length text)) (name-border-p (char text end))))))))

(defun attached-name-p (name text)
  "Find NAME in TEXT, ignoring case, with no ASCII letter or digit beside it."
  (flet ((word-at-p (index)
           (and (< -1 index (length text))
                (< (char-code (char text index)) 128)
                (alphanumericp (char text index)))))
    (loop for start = (search name text :test #'char-equal)
            then (search name text :test #'char-equal :start2 (1+ start))
          while start
          thereis (not (or (word-at-p (1- start)) (word-at-p (+ start (length name))))))))

(defun blank-ranges (text ranges)
  "Return a copy of TEXT with each (START . END) of RANGES replaced by spaces."
  (let ((copy (copy-seq text)))
    (loop for (start . end) in ranges
          do (fill copy #\Space :start start :end end))
    copy))

(defun source-name-occurs-p (name text)
  "Find NAME anywhere in source text: between borders, or as a name the reader would unescape."
  (check-type name string)
  (map-source-names (lambda (candidate)
                      (when (string-equal name candidate)
                        (return-from source-name-occurs-p t)))
                    text)
  (name-bounded-p name text))
