terraform {
  required_version = ">= 1.12.0"
  required_providers {
    http = {
      source  = "hashicorp/http"
      version = "~> 3.5.0"
    }
    oci = {
      source  = "oracle/oci"
      version = "~> 9.15.0"
    }
  }
}
