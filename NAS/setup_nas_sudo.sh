#!/usr/bin/env bash
set -euo pipefail

# --- Configuration ---
TARGET_USER="${SUDO_USER:-$USER}"
GROUP_NAME="data"
MOUNTS=("/storage" "/data" "/scratch")
FB_DIR="/home/${TARGET_USER}/containers/filebrowser"

. /etc/os-release
BACKPORTS="${UBUNTU_CODENAME:-$VERSION_CODENAME}-backports"

echo "==> 1. Installing base NAS packages & Cockpit from ${BACKPORTS}..."
apt-get update
apt-get install -y smartmontools samba podman
apt-get install -y -t "$BACKPORTS" cockpit cockpit-podman cockpit-files
systemctl enable --now cockpit.socket smartmontools.service

echo "==> 2. Ensuring '${GROUP_NAME}' group and mount permissions (2775)..."
if ! getent group "$GROUP_NAME" >/dev/null; then
    groupadd "$GROUP_NAME"
fi
usermod -aG "$GROUP_NAME" "$TARGET_USER"

for mnt in "${MOUNTS[@]}"; do
    mkdir -p "$mnt"
    chown -R :"${GROUP_NAME}" "$mnt"
    chmod 2775 "$mnt"
done

echo "==> 3. Configuring Samba shares for /storage, /data, /scratch..."
for share in storage data scratch; do
    if ! grep -q "^\[${share}\]" /etc/samba/smb.conf; then
        cat <<EOF >> /etc/samba/smb.conf

[${share}]
   path = /${share}
   browseable = yes
   read only = no
   guest ok = no
   valid users = @${GROUP_NAME}
   force group = ${GROUP_NAME}
   create mask = 0664
   directory mask = 2775
EOF
        echo "   Added Samba share: [${share}]"
    else
        echo "   Samba share [${share}] already exists, skipping."
    fi
done

testparm -s >/dev/null
systemctl restart smbd nmbd

echo "==> 4. Setting up weekly Cockpit auto-update timer..."
cat <<'EOF' > /usr/local/sbin/update-cockpit.sh
#!/usr/bin/env bash
set -euo pipefail
. /etc/os-release
BACKPORTS="${UBUNTU_CODENAME:-$VERSION_CODENAME}-backports"
apt-get update
DEBIAN_FRONTEND=noninteractive apt-get install -y -t "$BACKPORTS" cockpit cockpit-podman cockpit-files
EOF
chmod 755 /usr/local/sbin/update-cockpit.sh

cat <<'EOF' > /etc/systemd/system/update-cockpit.service
[Unit]
Description=Update Cockpit from Ubuntu backports
After=network-online.target
Wants=network-online.target

[Service]
Type=oneshot
ExecStart=/usr/local/sbin/update-cockpit.sh
EOF

cat <<'EOF' > /etc/systemd/system/update-cockpit.timer
[Unit]
Description=Run Cockpit backports update weekly

[Timer]
OnCalendar=Sun *-*-* 03:30:00
Persistent=true
RandomizedDelaySec=10m

[Install]
WantedBy=timers.target
EOF

systemctl daemon-reload
systemctl enable --now update-cockpit.timer

echo ""
echo "==> Done! Two quick manual steps left:"
echo "    1. Set your Samba password:  sudo smbpasswd -a ${TARGET_USER}"
echo "    2. Access Cockpit:           https://$(hostname -I | awk '{print $1}'):9090"
