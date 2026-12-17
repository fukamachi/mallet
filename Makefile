.PHONY: all help test test-unit test-cli test-spec test-spec-e2e bundle build clean docker-build docker-publish

VERSION ?= latest
IMAGE_NAME ?= fukamachi/mallet
LOCAL_IMAGE_NAME ?= mallet

all: build

help:
	@echo "Mallet Linter - Make targets:"
	@echo ""
	@echo "Build:"
	@echo "  make               - Build the mallet executable (default)"
	@echo "  make build         - Build the mallet executable"
	@echo "  make bundle        - Bundle dependencies for standalone distribution"
	@echo ""
	@echo "Testing:"
	@echo "  make test          - Run all tests (unit + CLI integration + core specs + core end-to-end)"
	@echo "  make test-unit     - Run unit tests only"
	@echo "  make test-cli      - Run CLI integration tests only"
	@echo "  make test-spec     - Run core spec cases in one SBCL process"
	@echo "  make test-spec-e2e - Run core end-to-end tests and lint core/ and spec/"
	@echo ""
	@echo "Docker:"
	@echo "  make docker-build  - Build the mallet Docker image"
	@echo "  make docker-publish - Push the mallet Docker image"
	@echo ""
	@echo "Other:"
	@echo "  make clean         - Clean compilation cache"
	@echo "  make help          - Show this help message"
	@echo ""

test: test-unit test-cli test-spec test-spec-e2e

test-unit:
	@echo "Running unit tests..."
	@qlot exec sbcl --noinform --non-interactive \
		--eval "(when (find-package '#:qlot/local-init/setup) (setf (symbol-value (find-symbol \"*PROJECT-ROOT*\" '#:qlot/local-init/setup)) #p\"$(CURDIR)/\"))" \
		--eval '(asdf:load-system :mallet/tests)' \
		--eval '(or (rove:run :mallet/tests) (uiop:quit -1))'

test-cli:
	@echo ""
	@echo "Running CLI integration tests..."
	@./tests/cli-integration-test.sh
	@./tests/cli-exit-code-test.sh
	@./tests/cli-config-validation-errors-test.sh
	@./tests/cli-end-of-options-separator-test.sh
	@./tests/cli-format-fix-option-handling-test.sh
	@./tests/cli-src-zero-violations-test.sh
	@./tests/test-infrastructure-hygiene-test.sh

test-spec:
	@sh tests/spec-test.sh

test-spec-e2e:
	@sh tests/spec-e2e-test.sh

bundle:
	@qlot bundle --exclude mallet/tests

build:
	@sbcl --noinform --non-interactive \
		--load init.lisp --eval "(asdf:make :mallet/executable)"

docker-build:
	docker build -t $(LOCAL_IMAGE_NAME):$(VERSION) .

docker-publish: docker-build
	docker tag $(LOCAL_IMAGE_NAME):$(VERSION) $(IMAGE_NAME):$(VERSION)
	docker push $(IMAGE_NAME):$(VERSION)

clean:
	@echo "Cleaning compilation cache and build artifacts..."
	@rm -f mallet
	@find . -name "*.fasl" -type f -delete
	@echo "Clean complete"
