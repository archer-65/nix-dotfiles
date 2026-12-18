output "backend" {
  description = "OCI backend settings shared by the infrastructure stacks."
  value = {
    bucket              = oci_objectstorage_bucket.state.name
    namespace           = data.oci_objectstorage_namespace.this.namespace
    region              = "eu-milan-1"
    auth                = "SecurityToken"
    config_file_profile = "DEFAULT"
  }
}

output "compartment_ocid" {
  value = oci_identity_compartment.state.id
}
