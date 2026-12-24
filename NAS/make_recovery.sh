#!/bin/sh
set -eu

ISO_PATH="/recovery/recovery.iso"
GRUB_CUSTOM="/etc/grub.d/40_custom"
GRUB_DEFAULT="/etc/default/grub"
ENTRY_NAME="Linux Mint Recovery"

# Ensure the script is run as root
if [ "$(id -u)" -ne 0 ]; then
    printf 'Error: Please run this script with sudo.\n' >&2
    exit 1
fi

# Verify the ISO exists at the expected path
if [ ! -f "${ISO_PATH}" ]; then
    printf 'Error: %s not found. Copy the ISO there first.\n' "${ISO_PATH}" >&2
    exit 1
fi

# Remove any existing copy of this entry to keep the script safe to re-run
if grep -q "menuentry \"${ENTRY_NAME}\"" "${GRUB_CUSTOM}" 2>/dev/null; then
    printf '==> Entry "%s" already exists in %s. Skipping append.\n' "${ENTRY_NAME}" "${GRUB_CUSTOM}"
else
    printf '==> Backing up %s to %s.bak...\n' "${GRUB_CUSTOM}" "${GRUB_CUSTOM}"
    cp -a "${GRUB_CUSTOM}" "${GRUB_CUSTOM}.bak"

    printf '==> Adding "%s" menuentry to %s...\n' "${ENTRY_NAME}" "${GRUB_CUSTOM}"
    cat <<EOF >> "${GRUB_CUSTOM}"

menuentry "${ENTRY_NAME}" {
    set isofile="${ISO_PATH}"
    insmod ext2
    insmod fat
    insmod loopback
    insmod iso9660
    search --no-floppy --set=root --file \$isofile
    loopback loop \$isofile
    linux (loop)/casper/vmlinuz boot=casper iso-scan/filename=\$isofile noprompt noeject quiet splash --
    initrd (loop)/casper/initrd.lz
}
EOF
fi

# Ensure GRUB menu is visible for 3 seconds on boot
if [ -f "${GRUB_DEFAULT}" ]; then
    printf '==> Backing up %s to %s.bak...\n' "${GRUB_DEFAULT}" "${GRUB_DEFAULT}"
    cp -a "${GRUB_DEFAULT}" "${GRUB_DEFAULT}.bak"

    if grep -q '^GRUB_TIMEOUT_STYLE=' "${GRUB_DEFAULT}"; then
        sed -i 's/^GRUB_TIMEOUT_STYLE=.*/GRUB_TIMEOUT_STYLE=menu/' "${GRUB_DEFAULT}"
    else
        echo 'GRUB_TIMEOUT_STYLE=menu' >> "${GRUB_DEFAULT}"
    fi

    if grep -q '^GRUB_TIMEOUT=' "${GRUB_DEFAULT}"; then
        sed -i 's/^GRUB_TIMEOUT=.*/GRUB_TIMEOUT=3/' "${GRUB_DEFAULT}"
    else
        echo 'GRUB_TIMEOUT=3' >> "${GRUB_DEFAULT}"
    fi
fi

# Regenerate grub.cfg
printf '==> Running update-grub...\n'
update-grub

# Verify the entry was written to /boot/grub/grub.cfg
printf '==> Verifying /boot/grub/grub.cfg...\n'
if grep -q "menuentry \"${ENTRY_NAME}\"" /boot/grub/grub.cfg; then
    printf 'Success! "%s" is now registered in /boot/grub/grub.cfg.\n' "${ENTRY_NAME}"
else
    printf 'Warning: Entry not found in /boot/grub/grub.cfg. Check %s.\n' "${GRUB_CUSTOM}" >&2
    exit 1
fi
