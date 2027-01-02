data "terraform_remote_state" "foundation" {
  backend = "oci"
  config = {
    bucket              = "nixos-terraform-state"
    namespace           = "axdl7wxhp60f"
    key                 = "foundation/terraform.tfstate"
    region              = "eu-milan-1"
    auth                = "SecurityToken"
    config_file_profile = "DEFAULT"
  }
}

locals {
  project_slug       = "nixos"
  target_compartment = data.terraform_remote_state.foundation.outputs.compartment_ocid
  vcn_cidr           = "10.0.0.0/16"
  ads                = [for ad in data.oci_identity_availability_domains.current.availability_domains : ad.name]
}

data "oci_identity_regions" "all" {}
data "oci_identity_compartment" "workload" {
  id = local.target_compartment
}
data "oci_identity_tenancy" "this" {
  tenancy_id = data.oci_identity_compartment.workload.compartment_id
}
data "oci_identity_availability_domains" "current" {
  compartment_id = local.target_compartment
}

resource "oci_core_vcn" "this" {
  display_name   = "${local.project_slug}-vcn"
  cidr_blocks    = [local.vcn_cidr]
  is_ipv6enabled = true
  dns_label      = local.project_slug

  compartment_id = local.target_compartment
}

resource "oci_core_subnet" "public" {
  display_name               = "${local.project_slug}-vcn-public-1"
  cidr_block                 = cidrsubnet(local.vcn_cidr, 8, 0)
  vcn_id                     = oci_core_vcn.this.id
  route_table_id             = oci_core_route_table.public.id
  security_list_ids          = [oci_core_default_security_list.lockdown.id]
  dns_label                  = "public"
  prohibit_public_ip_on_vnic = false

  compartment_id = local.target_compartment
}

resource "oci_core_internet_gateway" "this" {
  display_name = "${local.project_slug}-vcn-igw"
  vcn_id       = oci_core_vcn.this.id
  enabled      = true

  compartment_id = local.target_compartment
}

resource "oci_core_route_table" "public" {
  display_name = "${local.project_slug}-vcn-public-1"
  route_rules {
    network_entity_id = oci_core_internet_gateway.this.id
    destination       = "0.0.0.0/0"
    destination_type  = "CIDR_BLOCK"
  }
  vcn_id = oci_core_vcn.this.id

  compartment_id = local.target_compartment
}

resource "oci_core_default_security_list" "lockdown" {
  # No rule blocks: remove the VCN's default allow rules.
  manage_default_resource_id = oci_core_vcn.this.default_security_list_id

  compartment_id = local.target_compartment
}

resource "oci_core_network_security_group" "instance" {
  display_name = "${local.project_slug}-instance-nsg"
  vcn_id       = oci_core_vcn.this.id

  compartment_id = local.target_compartment
}

data "http" "public_ip" {
  count              = var.bootstrap_ssh ? 1 : 0
  url                = "https://api4.ipify.org"
  request_timeout_ms = 10000

  lifecycle {
    postcondition {
      condition     = self.status_code == 200 && can(cidrnetmask("${trimspace(self.response_body)}/32"))
      error_message = "Public IP discovery must return a single valid IPv4 address."
    }
  }
}

resource "oci_core_network_security_group_security_rule" "instance_ssh" {
  count                     = var.bootstrap_ssh ? 1 : 0
  description               = "Allow bootstrap SSH from the operator"
  network_security_group_id = oci_core_network_security_group.instance.id
  direction                 = "INGRESS"
  protocol                  = "6"
  source_type               = "CIDR_BLOCK"
  source                    = "${trimspace(data.http.public_ip[0].response_body)}/32"
  stateless                 = false

  tcp_options {
    destination_port_range {
      min = 22
      max = 22
    }
  }
}

resource "oci_core_network_security_group_security_rule" "instance_egress" {
  description               = "Allow all egress traffic"
  network_security_group_id = oci_core_network_security_group.instance.id
  direction                 = "EGRESS"
  protocol                  = "all"
  destination_type          = "CIDR_BLOCK"
  destination               = "0.0.0.0/0"
  stateless                 = false
}

data "oci_core_images" "ubuntu" {
  compartment_id   = local.target_compartment
  operating_system = "Canonical Ubuntu"
  shape            = "VM.Standard.A1.Flex"
  state            = "AVAILABLE"

  filter {
    name   = "operating_system_version"
    values = ["24.04 Minimal.*"]
    regex  = true
  }

  filter {
    name   = "display_name"
    values = ["^Canonical-Ubuntu-24\\.04-Minimal-aarch64-"]
    regex  = true
  }

  sort_by    = "TIMECREATED"
  sort_order = "DESC"

  lifecycle {
    postcondition {
      condition     = length(self.images) > 0
      error_message = "No Canonical Ubuntu 24.04 Minimal ARM image compatible with A1 was found."
    }
  }
}

resource "oci_core_instance" "this" {
  compartment_id       = local.target_compartment
  availability_domain  = local.ads[0]
  display_name         = "apollo"
  shape                = "VM.Standard.A1.Flex"
  preserve_boot_volume = false

  shape_config {
    ocpus         = 2
    memory_in_gbs = 12
  }
  source_details {
    source_type             = "image"
    source_id               = data.oci_core_images.ubuntu.images[0].id
    boot_volume_size_in_gbs = 50
    boot_volume_vpus_per_gb = 10
  }
  create_vnic_details {
    assign_ipv6ip             = false
    assign_private_dns_record = true
    assign_public_ip          = true
    subnet_id                 = oci_core_subnet.public.id
    nsg_ids                   = [oci_core_network_security_group.instance.id]
    hostname_label            = "apollo"
  }
  metadata = {
    ssh_authorized_keys = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBR9GjKkCrbAbfuQJXuMTh1I6agrhiHrxlEXhWgidvLS"
  }

  lifecycle {
    # Preserve the installed OS when the image catalog changes.
    ignore_changes = [source_details[0].source_id]

    precondition {
      condition = one([
        for region in data.oci_identity_regions.all.regions : region.name
        if region.key == data.oci_identity_tenancy.this.home_region_key
      ]) == "eu-milan-1"
      error_message = "Milan must be the tenancy home region for Always Free compute/storage."
    }
  }
}

module "deploy" {
  source = "github.com/nix-community/nixos-anywhere//terraform/install?ref=1.14.0"

  flake              = "${abspath("${path.module}/../..")}#apollo"
  build_on_remote    = true
  target_host        = oci_core_instance.this.public_ip
  target_user        = "ubuntu"
  instance_id        = oci_core_instance.this.id
  extra_files_script = abspath("${path.module}/host-key.sh")
  extra_environment = {
    TARGET_IP     = oci_core_instance.this.public_ip
    BOOTSTRAP_SSH = tostring(var.bootstrap_ssh)
    FLAKE_PATH    = abspath("${path.module}/../..")
  }

  depends_on = [oci_core_network_security_group_security_rule.instance_ssh, oci_core_network_security_group_security_rule.instance_egress]
}
