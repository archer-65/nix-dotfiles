data "oci_objectstorage_namespace" "this" {}

resource "oci_identity_compartment" "state" {
  compartment_id = var.tenancy_ocid
  name           = "nixos-state"
  description    = "Terraform state for the NixOS remote lab."
  enable_delete  = false

  lifecycle {
    prevent_destroy = true
  }
}

resource "oci_objectstorage_bucket" "state" {
  compartment_id        = oci_identity_compartment.state.id
  namespace             = data.oci_objectstorage_namespace.this.namespace
  name                  = "nixos-terraform-state"
  access_type           = "NoPublicAccess"
  storage_tier          = "Standard"
  versioning            = "Enabled"
  auto_tiering          = "Disabled"
  object_events_enabled = false

  lifecycle {
    prevent_destroy = true
  }
}
