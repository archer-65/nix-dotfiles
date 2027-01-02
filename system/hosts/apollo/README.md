# Apollo

ARM server on Oracle Cloud, with 2 OCPUs and 12 GB of RAM. It will run Karakeep, reached through Tailscale.

[infra/compute](../../../infra/compute/README.md) creates the instance. The settings shared with other servers are described in [system](../../README.md).

- No account has a password, so the serial console only shows boot messages. If I lose the SSH keys, I have to replace the instance.
- Only five boot entries are kept, because the EFI partition is 512 MB.
- Secrets are encrypted for the SSH host key. A new instance has a new key, so encrypt them again before the first switch. It also has to join Tailscale again.
- Leave the public SSH port open until Tailscale works, then close it with `bootstrap_ssh` in the compute stack.

## Costs

The account is Pay As You Go, so anything over the free limits is billed. The [free part](https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier_topic-Always_Free_Resources.htm), in the home region only, is:

- 1,500 OCPU hours and 9,000 GB hours a month. Apollo uses almost all of it, so delete the old instance before creating a new one.
- 200 GB of disks in total, and five volume backups.

Budgets only send an email. To block larger instances, set the compartment quotas `standard-a1-core-count` to 2 and `standard-a1-memory-count` to 12. They apply to each availability domain, so set them to 0 in the ones Apollo doesn't use.

Oracle can also take back free instances that look idle. Keep backups somewhere else.

## Before the first start

- [ ] Finish the SSH and age work: both YubiKeys can log in, and the age key is separate from the SSH host key.
- [ ] Update nixpkgs and check that Karakeep evaluates. On 2027-01-01 it didn't, because of an insecure `pnpm`.
- [ ] Set `stateVersion` to the release being installed.
- [ ] Set the budget alert and the quotas.
- [ ] Create the Tailscale tag and OAuth client.
- [ ] Decide where to back up `/var/lib/karakeep`.
