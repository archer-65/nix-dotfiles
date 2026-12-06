#!/usr/bin/env bash
set -euo pipefail
umask 077

# extra_files_script runs inside the installer's temporary directory.
[[ "${BOOTSTRAP_SSH:-false}" == true ]] || { echo "Enable bootstrap_ssh before installation." >&2; exit 1; }
: "${FLAKE_PATH:?}"

# Wait for cloud-init and an independently verified Ubuntu host key.
echo "Waiting for verified SSH access to ubuntu@${TARGET_IP:?}; verify its fingerprint through OCI and add it to known_hosts."
ready=false
for attempt in {1..60}; do
  if ssh -o BatchMode=yes -o StrictHostKeyChecking=yes -o ConnectTimeout=5 \
    -o ConnectionAttempts=1 "ubuntu@$TARGET_IP" true 2>/dev/null; then
    ready=true
    break
  fi
  sleep 5
done
[[ "$ready" == true ]] || { echo "Verified bootstrap SSH is unavailable." >&2; exit 1; }
install -d -m 0755 etc etc/ssh
ssh-keygen -q -t ed25519 -N '' -C apollo -f etc/ssh/ssh_host_ed25519_key
chmod 0600 etc/ssh/ssh_host_ed25519_key
install -m 0644 etc/ssh/ssh_host_ed25519_key.pub "$FLAKE_PATH/system/hosts/apollo/host-key.pub"
ssh-keygen -lf etc/ssh/ssh_host_ed25519_key.pub
echo "SOPS SSH recipient:"
cat etc/ssh/ssh_host_ed25519_key.pub
