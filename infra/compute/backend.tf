terraform {
  backend "oci" {
    bucket              = "nixos-terraform-state"
    namespace           = "axdl7wxhp60f"
    key                 = "compute/terraform.tfstate"
    region              = "eu-milan-1"
    auth                = "SecurityToken"
    config_file_profile = "DEFAULT"
  }
}
