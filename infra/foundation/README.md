# Foundation

This stack creates the `nixos` workload compartment, limits compute and storage allocation, and sets up tenancy-wide budget alerts. Its remote state is `foundation/terraform.tfstate`.

`tenancy_ocid` and `budget_alert_email` live in a local `terraform.tfvars`. Changes here use an administrative OCI session. The workload compartment has `prevent_destroy`.

## What the limits cover

In `nixos`, the quotas allow A1 with up to 2 OCPUs and 12 GB RAM in Milan, and up to 200 GB of combined boot/block volumes. Other compute quotas and volume backups are zeroed. These limits are availability-domain scoped; Milan has one availability domain.

They do not restrict other compartments, all service families or volume performance settings. They also do not account for monthly A1 hours already consumed elsewhere. Operator IAM permissions are not managed here.

The monthly budget is 1 in the account's billing currency, with emails at 0.10 actual spend and 1 forecast spend. Alerts can arrive late and don't cap charges.
