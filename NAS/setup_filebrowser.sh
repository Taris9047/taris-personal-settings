#!/usr/bin/env bash
set -euo pipefail

CONTAINER_NAME="filebrowser"
QUADLET_DIR="${HOME}/.config/containers/systemd"
QUADLET_FILE="${QUADLET_DIR}/${CONTAINER_NAME}.container"
FB_DIR="${HOME}/containers/filebrowser/data"
GROUP_NAME="data"

echo "==> 1. Checking '${GROUP_NAME}' group membership..."
if ! id -nG "$USER" | grep -qw "$GROUP_NAME"; then
    echo "Error: '${USER}' is not in the '${GROUP_NAME}' group in this shell."
    echo "Log out and back in (or run 'newgrp ${GROUP_NAME}') and re-run."
    exit 1
fi

echo "==> 2. Ensuring FileBrowser Quantum v2 config.yaml (port 8080)..."
mkdir -p "${FB_DIR}/tmp"
if [[ ! -f "${FB_DIR}/config.yaml" ]]; then
    cat <<'YAML' > "${FB_DIR}/config.yaml"
http:
  port: 8080
server:
  cacheDir: /home/filebrowser/data/tmp
  sources:
    - path: /srv/storage
      name: storage
    - path: /srv/data
      name: data
    - path: /srv/scratch
      name: scratch
YAML
    echo "   Created ${FB_DIR}/config.yaml"
else
    echo "   Existing ${FB_DIR}/config.yaml found, keeping it."
fi

echo "==> 3. Writing Podman Quadlet file: ${QUADLET_FILE}..."
mkdir -p "$QUADLET_DIR"
cat <<'UNIT' > "$QUADLET_FILE"
[Unit]
Description=FileBrowser Quantum (Rootless Podman)
After=network-online.target
Wants=network-online.target

[Container]
Image=ghcr.io/gtsteffaniak/filebrowser:stable
ContainerName=filebrowser
AutoUpdate=registry
GroupAdd=keep-groups
PublishPort=8080:8080
Volume=/storage:/srv/storage
Volume=/data:/srv/data
Volume=/scratch:/srv/scratch
Volume=%h/containers/filebrowser/data:/home/filebrowser/data

[Service]
Restart=always
TimeoutStartSec=120

[Install]
WantedBy=default.target
UNIT

echo "==> 4. Enabling lingering so user services run at boot..."
loginctl enable-linger "$USER" 2>/dev/null || true

echo "==> 5. Migrating standalone container to systemd..."
if podman container exists "$CONTAINER_NAME"; then
    echo "   Removing old standalone container '${CONTAINER_NAME}'..."
    podman rm -f "$CONTAINER_NAME" >/dev/null
fi

systemctl --user daemon-reload
systemctl --user start "${CONTAINER_NAME}.service"

echo "==> 6. Enabling daily Podman auto-update timer..."
systemctl --user enable --now podman-auto-update.timer

IP=$(hostname -I | awk '{print $1}')
echo ""
echo "==> Done! FileBrowser Quantum is now managed by systemd."
echo "    Web UI:      http://${IP}:8080"
echo "    Status:      systemctl --user status ${CONTAINER_NAME}.service"
echo "    Logs:        journalctl --user -u ${CONTAINER_NAME}.service -f"
echo "    Check upd.:  podman auto-update --dry-run"

