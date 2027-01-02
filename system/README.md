# Servers

Notes on how I set up headless machines. Apollo is the first one, but the same modules should work for the old desktop, a Raspberry Pi or a VM.

- `modules/core/server.nix` has what every server needs: SSH with keys only, no passwords, UTC, networkd, small logs, a watchdog.
- `modules/services/tailscale.nix` starts Tailscale and can enroll the machine.
- `hosts/<name>/` has what is specific to one machine: disks, network card, memory limits, services.

When a setting would be the same on the next server, put it in the module.

## Adding a server

1. Create `hosts/<name>/` and add the host to `flake.nix`. `stateVersion` is the release you install, and it never changes after that.
2. Enable `core.server` and `services.tailscale`.
3. If it needs secrets, give it its own file and its own key in `.sops.yaml`, so that it can't read the secrets of other hosts.
4. Evaluate the other hosts too, since they share the modules.
5. Set up backups for anything that isn't in this repository, and try a restore.

Servers are reached through Tailscale, with no ports open to the internet.

## Joining Tailscale

The simple way is to run `sudo tailscale up` once and log in.

To do it automatically, use an OAuth client. Its secret works like an auth key, but auth keys expire after 90 days at most and this one doesn't. The device must have a tag.

1. Add the tag to `tagOwners` in the tailnet policy, and decide what it can reach.
2. Create an OAuth client with that tag and only the `auth_keys` scope.
3. Save the secret, encrypted, in `hosts/<name>/secrets.yaml` as `tailscale_oauth_secret`. Add the file to Git or the flake won't see it.
4. Set it in `options.nix`:

   ```nix
   services.tailscale = {
     enable = true;
     oauth = {
       sopsFile = ./secrets.yaml;
       tags = ["tag:server"];
     };
   };
   ```

The secret is only used to join. It isn't needed again after a reboot, but it is after a reinstall.

Anyone with root on the server can read the secret and add devices with that tag. Use a different client for each server, and revoke it if the server is lost.

See the Tailscale docs on [OAuth clients](https://tailscale.com/kb/1215/oauth-clients) and [auth keys](https://tailscale.com/kb/1085/auth-keys).
