# Apollo compute

One A1 VM in Milan, with 2 OCPUs, 12 GB RAM and a disposable 50 GB boot disk at 10 VPU/GB. It uses the foundation compartment and stores state at `compute/terraform.tfstate`.

Ubuntu 24.04 Minimal ARM is the bootstrap OS. [nixos-anywhere 1.14.0](https://github.com/nix-community/nixos-anywhere/tree/1.14.0/terraform/install) builds and installs NixOS on the target.

## Bootstrap and access

The install runs from the workstation with Nix, Git, Bash, jq and OpenSSH available, plus the configured YubiKey SSH key in ssh-agent.

Bootstrap SSH defaults to enabled and allows only the workstation IPv4 returned by `api4.ipify.org`. A changed public IP needs a new plan.

During installation, the hook waits for verified SSH access: Ubuntu's fingerprint needs checking through the OCI console and adding to local known_hosts from another terminal. The hook then generates a fresh Ed25519 host key and injects it at `/etc/ssh/ssh_host_ed25519_key`, mode `0600`.

**Security limitation:** this verification only covers the hook's readiness check. nixos-anywhere 1.14.0 disables host-key checking for its own SSH connections, including after kexec. A network attacker able to intercept those connections could obtain the new private host key. Do not rely on this installer where that threat is unacceptable.

The new fingerprint is printed and the public key is saved to `system/hosts/apollo/host-key.pub`. Private material stays in the installer's temporary directory, outside Git, Terraform state and the Nix store. The installer cleans it up on exit; after a forcibly interrupted process, remove any leftovers manually.

After boot, the new fingerprint can be checked against `host-key.pub`. Tailscale enrollment is manual until an auth key is configured; see [Apollo's notes](../../system/hosts/apollo/README.md#tailscale). Once administrative access through Tailscale works, `bootstrap_ssh = false` in the local `terraform.tfvars` closes public SSH and stops IP discovery on the next apply.

## Updates and recovery

Routine applies and flake edits do not reinstall NixOS. The installer runs when the instance ID changes; replacing its Terraform resource also wipes the target.

**A plain apply is not a safe retry after a failed installation:** the instance may already have left Ubuntu, so the readiness check cannot connect. With `bootstrap_ssh = true`, a replacement plan is needed instead:

```sh
terraform plan -replace=oci_core_instance.this -out=compute.tfplan
terraform apply compute.tfplan
```

This destroys the existing instance and its boot disk. The replacement Ubuntu host key needs verification; a reused public IP may also have a stale known_hosts entry.

For recovery, `bootstrap_ssh = true` reopens SSH from the current IPv4. It must also be enabled before replacement. The old instance and boot disk are destroyed first; there is no paid shape fallback or overlapping instance.

Subnet security lists allow no traffic. NSGs allow outbound traffic and temporary `/32` SSH. Tailscale uses outbound connections or DERP; no public service ports are open.

## SOPS

Apollo uses `sops.age.sshKeyFile` to read its host key directly, with the `ssh-ed25519 …` public key as the SOPS age recipient, without conversion. This bypasses the converted-key import from `sshKeyPaths` and `keyFile` on Apollo; other hosts are unchanged.

Apollo has no encrypted secrets yet. They will need a separate SOPS rule with the host's SSH recipient and an independent personal recovery recipient. Replacement requires rewrapping them for the new key before activation; the install hook doesn't automate that step.

## Cost checks

These allowances are shared across the tenancy, including other compartments and detached volumes:

| Shared free allowance | This stack |
| --- | --- |
| A1: 1,500 OCPU-hours / 9,000 GB-hours per month | Up to 1,488 / 8,928 in 31 days |
| Boot and block volumes: 200 GB in the home region | 50 GB at 10 VPU/GB; no backups or extra disks |
| PAYG Object Storage: 10 GB Standard; 50,000 API requests/month | State objects and their retained versions |
| Outbound transfer: 10 TB/month | Not capped by this configuration |

Other A1 usage and replacements consume the same monthly allowance. The Ubuntu platform image still needs checking for free eligibility, and the plan for unexpected resources or performance tiers. Milan must be the tenancy's home region; Terraform checks this before creating the instance.

[OCI Always Free allowances](https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier_topic-Always_Free_Resources.htm)
