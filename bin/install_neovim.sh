#!/bin/sh
set -e

#
# Let's install neovim to the system.
# Usage: ./install_neovim.sh [version]
# Example: ./install_neovim.sh v0.13.0
#
# --> NvChad is the best!!
#

CWD="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"

NVCHAD_GOOD_VER="${1:-v0.11.7}"
printf 'Target Neovim Version: %s\n' "${NVCHAD_GOOD_VER}"

#
# Checking if nvim is already installed!!
#
if command -v nvim >/dev/null 2>&1; then
  NVIM_VERSION="$(nvim --version | awk -F' ' 'NR==1{print $2}')"
  printf 'Neovim %s found in the path!!\n' "${NVIM_VERSION}"
  if [ "${NVIM_VERSION}" = "${NVCHAD_GOOD_VER}" ]; then
    printf 'Guess what? we have the target Neovim version!!\n'
    if command -v lua >/dev/null 2>&1; then
      printf 'We also have lua!!\nYou can install NvChad now!!\n'
    else
      printf 'All that we are missing is lua!!\n'
    fi
    printf 'Exiting without doing anything...\n'
    exit 0
  else
    printf 'Different Neovim Version found (%s). Requested: %s\n' "${NVIM_VERSION}" "${NVCHAD_GOOD_VER}"
    printf 'Continue and install %s? [y/N]: ' "${NVCHAD_GOOD_VER}"
    read -r REPLY
    case "${REPLY}" in
      [yY]|[yY][eE][sS])
        printf 'Continuing with installation of %s...\n' "${NVCHAD_GOOD_VER}"
        ;;
      *)
        printf 'Exiting without doing anything...\n'
        exit 0
        ;;
    esac
  fi
fi

#
# Check up if we have all the programs...
#
command -v git >/dev/null 2>&1   || { printf 'Error: we need git!!\n'; exit 1; }
command -v cmake >/dev/null 2>&1 || { printf 'Error: we need cmake!!\n'; exit 1; }
command -v make >/dev/null 2>&1  || { printf 'Error: we need make!!\n'; exit 1; }
command -v gcc >/dev/null 2>&1   || { printf 'Error: we need a toolchain: i.e. build-essential\n'; exit 1; }

# Making work directory...
WORK_DIR="$(mktemp -d -t neovim-XXXXXXXXXXXXXXXX)"
trap 'rm -rf "${WORK_DIR}"' EXIT

cd "${WORK_DIR}"

# Cloning git
printf 'Actually doing the compilation stuff\n'
rm -rf "${WORK_DIR}/neovim"
git clone https://github.com/neovim/neovim.git "${WORK_DIR}/neovim"
cd "${WORK_DIR}/neovim"

printf 'Checking out %s\n' "${NVCHAD_GOOD_VER}"
git checkout "${NVCHAD_GOOD_VER}"
make CMAKE_BUILD_TYPE=RelWithDebInfo

# installs everything to /usr/local/
sudo make install

cd "${CWD}" # Returning to the current directory...
printf 'Deleting the work directory..\n'

printf '\n\n'
printf 'Neovim %s Installed!!\n' "${NVCHAD_GOOD_VER}"
printf '\n\n'
