output "compartment_ocid" {
  description = "Workload compartment for the compute stack."
  value       = oci_identity_compartment.workload.id
}

output "budget_ocid" {
  value = oci_budget_budget.tenancy.id
}
