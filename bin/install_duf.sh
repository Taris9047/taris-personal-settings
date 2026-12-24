#!/bin/sh -e

#
# Duf installation script.
#

GIT_REPO='https://github.com/muesli/duf.git'
PREFIX='/usr/local'
GO_INSTALL_SCRIPT='install_golang.sh' 

# Resolve the directory where this script lives
SCRIPT_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"

# Also check /usr/local/go/bin in case Go is installed but not yet in PATH
if ! command -v go >/dev/null 2>&1 && [ -x "${PREFIX}/go/bin/go" ]; then
    export GOROOT="${PREFIX}/go"
    export PATH="${PREFIX}/go/bin:${PATH}"
fi

# If Go is still not found, run the Go install script in the same directory
if ! command -v go >/dev/null 2>&1; then
    printf 'Golang not found in PATH.\n'
    GO_SCRIPT_PATH="${SCRIPT_DIR}/${GO_INSTALL_SCRIPT}"

    if [ ! -f "${GO_SCRIPT_PATH}" ]; then
        printf 'Error: Go install script not found at %s\n' "${GO_SCRIPT_PATH}" >&2
        exit 1
    fi

    printf 'Running %s to install Golang...\n' "${GO_SCRIPT_PATH}"
    sh "${GO_SCRIPT_PATH}"

    # Export GOROOT and PATH for the rest of this script's execution
    export GOROOT="${PREFIX}/go"
    export PATH="${PREFIX}/go/bin:${PATH}"

    if ! command -v go >/dev/null 2>&1; then
        printf 'Error: Golang installation finished, but go is still not available.\n' >&2
        exit 1
    fi
fi

WORK_DIR="$(mktemp -d -t duf-XXXXXXXXXXXXXX)"
cleanup() {
    rm -rf "${WORK_DIR}"
}
trap cleanup EXIT

cd "${WORK_DIR}"

git clone "${GIT_REPO}" ./duf && cd ./duf && GOPATH="${HOME}/.go" go build && sudo cp -rfv ./duf "${PREFIX}/bin/"

printf 'Duf Installed!!\n'
