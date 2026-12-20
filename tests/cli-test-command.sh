resolve_test_cli() {
    local cli="$1"

    if [[ "$cli" != */* ]]; then
        cli=$(type -P -- "$cli") || {
            printf 'CLI command not found: %s\n' "$1" >&2
            return 127
        }
    fi

    case "$cli" in
        /*) printf '%s\n' "$cli" ;;
        *) printf '%s/%s\n' "$PWD" "$cli" ;;
    esac
}
