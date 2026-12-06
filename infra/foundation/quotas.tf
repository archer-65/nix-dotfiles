resource "oci_limits_quota" "workload" {
  compartment_id = var.tenancy_ocid
  name           = "nixos-free-tier"
  description    = "A1 and boot/block storage limits for the NixOS lab in Milan."

  statements = [
    "zero compute quotas in compartment ${oci_identity_compartment.workload.name}",
    "zero compute-core quotas in compartment ${oci_identity_compartment.workload.name}",
    "zero compute-memory quotas in compartment ${oci_identity_compartment.workload.name}",
    "set compute-core quota standard-a1-core-count to 2 in compartment ${oci_identity_compartment.workload.name} where request.region = eu-milan-1",
    "set compute-memory quota standard-a1-memory-count to 12 in compartment ${oci_identity_compartment.workload.name} where request.region = eu-milan-1",
    "zero block-storage quotas in compartment ${oci_identity_compartment.workload.name}",
    "set block-storage quota total-storage-gb to 200 in compartment ${oci_identity_compartment.workload.name} where request.region = eu-milan-1",
  ]
}
