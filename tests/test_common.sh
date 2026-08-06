#!/usr/bin/env bash

# Find the newest installed compiler without asking Stack to re-evaluate the
# package. This keeps independent test runners cheap after the first build.
find_installed_tulam() {
    local project_root="$1"
    local candidate=""
    local path

    if [ ! -d "$project_root/.stack-work/install" ]; then
        return 0
    fi

    while IFS= read -r path; do
        if [ -x "$path" ] && { [ -z "$candidate" ] || [ "$path" -nt "$candidate" ]; }; then
            candidate="$path"
        fi
    done < <(find "$project_root/.stack-work/install" -type f -path '*/bin/tulam' -print 2>/dev/null)

    printf '%s\n' "$candidate"
}

compiler_inputs_are_current() {
    local project_root="$1"
    local compiler="$2"
    local input
    local newer_source

    [ -x "$compiler" ] || return 1

    for input in package.yaml stack.yaml stack.yaml.lock tulam.cabal; do
        if [ -e "$project_root/$input" ] && [ "$project_root/$input" -nt "$compiler" ]; then
            return 1
        fi
    done

    newer_source=$(find "$project_root/src" "$project_root/app" \
        -type f \( -name '*.hs' -o -name '*.lhs' -o -name '*.hsc' \) \
        -newer "$compiler" -print -quit 2>/dev/null)
    [ -z "$newer_source" ]
}

# Resolve one up-to-date compiler per suite. Parent runners export TULAM_BIN so
# child scripts do not re-enter Stack or trigger another build-plan check.
resolve_tulam_compiler() {
    local project_root="$1"
    local candidate

    if [ -n "${TULAM_BIN:-}" ]; then
        if [ ! -x "$TULAM_BIN" ]; then
            echo "Tulam compiler not found or not executable: $TULAM_BIN" >&2
            return 1
        fi
        return 0
    fi

    candidate=$(find_installed_tulam "$project_root")
    if compiler_inputs_are_current "$project_root" "$candidate"; then
        TULAM_BIN="$candidate"
        export TULAM_BIN
        echo "[setup] Using cached Tulam compiler."
        return 0
    fi

    echo "[setup] Building the Tulam compiler..."
    (cd "$project_root" && stack build tulam:exe:tulam)

    TULAM_BIN=$(find_installed_tulam "$project_root")
    if [ ! -x "$TULAM_BIN" ]; then
        echo "Tulam compiler was not installed by Stack." >&2
        return 1
    fi
    export TULAM_BIN
}
