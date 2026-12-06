# OCI remote lab

The OCI side of my NixOS lab. It runs in `eu-milan-1` on a PAYG account and is sized around OCI's free allowances.

## Stacks

| Directory | What it manages |
| --- | --- |
| [state](state/README.md) | Private, versioned Terraform state bucket |
| [foundation](foundation/README.md) | Workload compartment, quotas and budget alerts |
| [compute](compute/README.md) | Apollo's network, A1 instance and NixOS installation |

Each directory is a separate Terraform stack with its own remote state. The order above reflects their dependencies: state and foundation stay in place when compute is torn down. There is no root stack.

The configuration uses Terraform >= 1.12 and the OCI `DEFAULT` profile with `SecurityToken` authentication. Local variable files, state and saved plans are ignored by Git. Plans are reviewed before applying.

From a stack directory, the usual workflow is:

```sh
terraform init
terraform plan -out=stack.tfplan
terraform apply stack.tfplan
```

Apollo's [compute notes](compute/README.md) cover installation, access and recovery. Its secrets are kept separate from personal home-manager secrets.

## Cost

The [foundation quotas and budget](foundation/README.md#what-the-limits-cover) are guardrails, not a spending cap. Usage elsewhere in the tenancy counts too, so the [compute cost checks](compute/README.md#cost-checks) matter before provisioning; actual charges still need checking afterwards.
