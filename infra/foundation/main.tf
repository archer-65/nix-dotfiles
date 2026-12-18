resource "oci_identity_compartment" "workload" {
  compartment_id = var.tenancy_ocid
  name           = "nixos"
  description    = "Compartment for NixOS managed instances."
  enable_delete  = false

  lifecycle {
    prevent_destroy = true
  }
}
