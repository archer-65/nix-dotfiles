output "public_ip" {
  value = oci_core_instance.this.public_ip
}

output "instance_ocid" {
  value = oci_core_instance.this.id
}
