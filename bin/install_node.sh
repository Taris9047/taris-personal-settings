#!/bin/sh
set -e
#
# nodeJS installation for Linux
#

# 1. Fetch the latest NVM release tag dynamically (POSIX-compliant)
LATEST_NVM=$(curl -fs -o /dev/null -w '%{url_effective}' https://github.com | awk -F'/' '{print $NF}')

# 2. Download and run the NVM installer using sh
curl -fsSL "https://githubusercontent.com{LATEST_NVM}/install.sh" | sh

# 3. Load NVM into the current POSIX shell session (using '.' instead of 'source')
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
