# Apollo

ARM NixOS host on OCI A1, with 2 OCPUs, 12 GB RAM and a disposable boot disk. Provisioning is described in [infra/compute](../../../infra/compute/README.md).

## Server profile

`system.modules.core.server.enable` uses declarative SSH keys, locks password login for root and the primary user, and defaults to passwordless wheel sudo. Keep the administrative SSH key available; there is no console password fallback. Users are immutable: change them here, not with `passwd` or `useradd`.

The OCI serial console shows boot messages only, since no account has a password. Without the SSH key, the way back in is to replace the instance.

The profile keeps five systemd-boot entries to leave room on Apollo's 512 MiB EFI partition.

Apollo uses networkd with a 30-second wait for IPv4, limits Nix to one two-core build at a time, and uses bounded journals and zram swap.

## Tailscale

`system.modules.services.tailscale.enable` starts the daemon. Enrollment remains manual until an encrypted auth key is configured; no key is included in this repository.

When ready:

1. Use `host-key.pub` as Apollo's SSH age recipient in a separate SOPS rule for `system/hosts/apollo/secrets.yaml`. Include an independent personal recovery recipient.
2. Create a short-lived, single-use, non-ephemeral Tailscale **auth key**. Use only tags allowed by the tailnet policy, and preapprove the device if approval is required.
3. Encrypt it in `secrets.yaml` under `tailscale_auth_key`. Add the encrypted file to Git so the flake can include it.
4. Set `system.modules.services.tailscale.auth.sopsFile = ./secrets.yaml;` in `options.nix`.

The module decrypts the key to a root-only runtime file and passes its path to NixOS's `tailscaled-autoconnect` service. It orders enrollment after SOPS when systemd activation is used. It does not enable Tailscale SSH, subnet routing, exit-node features or public UDP ingress. Continue using OpenSSH and the existing tailnet access policy.

Enrollment state lives in `/var/lib/tailscale`; rebooting does not consume another key. Key expiry does not itself disconnect an enrolled device, but node-key expiry and tailnet policy still apply. A replacement loses enrollment state and needs a fresh auth key. Rewrap the encrypted secrets for its new host key before activation; provisioning does not automate that yet.

Keep bootstrap SSH open until Tailscale access is verified. Public SSH is closed through the compute stack's `bootstrap_ssh` setting, not by this module.

References: [NixOS Tailscale options](https://search.nixos.org/options?query=services.tailscale), [auth keys](https://tailscale.com/kb/1085/auth-keys), [SOPS enrollment example](https://simonshine.dk/articles/tailscale-api-authentication-sops-nix/).
