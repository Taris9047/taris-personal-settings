#!/bin/sh
set -eu

#
# Golang automatic source install script
#
# Reference: https://go.dev/doc/install/source
#

GO_PREFIX='/usr/local'

# Detect CPU architecture for the bootstrap binary
MACHINE="$(uname -m)"
case "${MACHINE}" in
    x86_64|amd64)   GO_ARCH="amd64" ;;
    aarch64|arm64)  GO_ARCH="arm64" ;;
    *)
        printf 'Unsupported architecture: %s\n' "${MACHINE}" >&2
        exit 1
        ;;
esac

# Fetch the latest Go version string (e.g., "go1.26.2" -> "1.26.2")
printf '==> Checking latest Go version...\n'
LATEST_TAG="$(wget -qO- 'https://go.dev/VERSION?m=text' | head -n 1 | tr -d '[:space:]')"
GO_VERSION="${LATEST_TAG#go}"

if [ -z "${GO_VERSION}" ]; then
    printf 'Error: Failed to retrieve the latest Go version from go.dev\n' >&2
    exit 1
fi

printf '==> Latest Go version detected: %s\n' "${GO_VERSION}"

URL_GO="https://go.dev/dl/go${GO_VERSION}.src.tar.gz"

# Check if an existing Go installation can be used to bootstrap; otherwise download the latest binary
WORK_DIR="$(mktemp -d -t golang-XXXXXXXXXX)"
cleanup() {
    rm -rf "${WORK_DIR}"
}
trap cleanup EXIT

cd "${WORK_DIR}"

if command -v go >/dev/null 2>&1; then
    CURRENT_GO_VERSION="$(go version | awk '{print $3}')"
    if [ "${CURRENT_GO_VERSION}" = "go${GO_VERSION}" ]; then
        printf 'Go %s is already installed. Nothing to do.\n' "${GO_VERSION}"
        exit 0
    fi
    GO_BOOTSTRAP_PATH="$(go env GOROOT)"
    printf '==> Using existing Go (%s) at %s as bootstrap...\n' "${CURRENT_GO_VERSION}" "${GO_BOOTSTRAP_PATH}"
else
    # Fallback: download the official prebuilt binary of the latest release to bootstrap
    printf '==> No existing Go found. Downloading bootstrap binary for linux-%s...\n' "${GO_ARCH}"
    URL_BOOTSTRAP="https://go.dev/dl/go${GO_VERSION}.linux-${GO_ARCH}.tar.gz"
    wget -q --show-progress "${URL_BOOTSTRAP}" -O go-bootstrap.tar.gz
    mkdir -p "${WORK_DIR}/go-bootstrap"
    tar -xf go-bootstrap.tar.gz -C "${WORK_DIR}/go-bootstrap" --strip-components=1
    GO_BOOTSTRAP_PATH="${WORK_DIR}/go-bootstrap"
fi

# Download and compile the latest Go from source
printf '==> Downloading Go %s source...\n' "${GO_VERSION}"
wget -q --show-progress "${URL_GO}" -O go-src.tar.gz
tar -xf go-src.tar.gz

printf '==> Compiling Go %s from source...\n' "${GO_VERSION}"
cd "${WORK_DIR}/go/src"
GOROOT_BOOTSTRAP="${GO_BOOTSTRAP_PATH}" ./make.bash

# Replace previous Go installation only AFTER the build succeeds
printf '==> Installing Go %s to %s/go...\n' "${GO_VERSION}" "${GO_PREFIX}"
sudo rm -rf "${GO_PREFIX}/go"
sudo cp -a "${WORK_DIR}/go" "${GO_PREFIX}/"

printf '\nGolang %s installation finished. Make sure GOROOT and PATH are set:\n' "${GO_VERSION}"
printf 'export GOROOT=%s/go\n' "${GO_PREFIX}"
printf 'export PATH=%s/go/bin:$PATH\n' "${GO_PREFIX}"
