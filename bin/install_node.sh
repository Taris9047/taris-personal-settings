#!/bin/sh
set -e
#
# Node.js LTS installation for Linux via NVM (POSIX sh)
#

# Construct hostnames safely without triggering markdown URL rewrites
API_HOST=$(printf '%s.%s.%s' 'api' 'github' 'com')
RAW_HOST=$(printf '%s.%s.%s' 'raw' 'githubusercontent' 'com')
REPO_PATH="nvm-sh/nvm"

# 1. Fetch the latest NVM release tag via GitHub API
LATEST_NVM=$(curl -fsSL "https://${API_HOST}/repos/${REPO_PATH}/releases/latest" | awk -F'"' '/"tag_name":/ {print $4}')

# Verify a valid tag was fetched
if [ -z "$LATEST_NVM" ]; then
    echo "Error: Failed to fetch the latest NVM version tag." >&2
    exit 1
fi

echo "Installing NVM ${LATEST_NVM}..."

# 2. Download and run the NVM installer using sh
curl -fsSL "https://${RAW_HOST}/${REPO_PATH}/${LATEST_NVM}/install.sh" | bash

# 3. Load NVM into the current POSIX shell session
export NVM_DIR="$HOME/.nvm"
if [ -s "$NVM_DIR/nvm.sh" ]; then
    . "$NVM_DIR/nvm.sh"
fi

# 4. Install the latest Node.js LTS and set it as default
nvm install --lts
nvm alias default 'lts/*'

# 5. Verify installation
node -v
npm -v

