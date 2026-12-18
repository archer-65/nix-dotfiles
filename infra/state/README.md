# Terraform state

The three stacks share a private, versioned Object Storage bucket in the `nixos-state` compartment in Milan. Each uses a different object key; this stack's key is `state/terraform.tfstate`.

| Backend setting | Value |
| --- | --- |
| Bucket | `nixos-terraform-state` |
| Namespace | `axdl7wxhp60f` |
| Region | `eu-milan-1` |

The stack takes `tenancy_ocid` from a local `terraform.tfvars`. The backend is already configured, so a new checkout doesn't need state migration.

## Storage and recovery

Versioning leaves a way back after a bad state write, but old versions count toward PAYG's shared 10 GB Standard storage allowance and 50,000 monthly API requests. They don't expire automatically.

Restoring an object version requires stopping all Terraform writers first. A lock should only be forced after confirming its owner has stopped.

The bucket and compartment have `prevent_destroy`. Teardown means migrating and verifying every stack's state elsewhere first; deleting the compartment also requires `enable_delete = true`.

The backend has a bootstrap dependency on its own bucket. In a new tenancy the bucket would need to be created with local state first, followed by backend configuration and `terraform init -migrate-state`.
