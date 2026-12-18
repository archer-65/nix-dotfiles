variable "tenancy_ocid" {
  description = "OCI tenancy containing the lab."
  type        = string
}

variable "budget_alert_email" {
  description = "Email address receiving actual and forecast budget alerts."
  type        = string

  validation {
    condition     = can(regex("^[^[:space:]@]+@[^[:space:]@]+\\.[^[:space:]@]+$", var.budget_alert_email))
    error_message = "Provide a valid email address."
  }
}
