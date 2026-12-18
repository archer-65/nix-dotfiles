variable "bootstrap_ssh" {
  description = "Allow public SSH from the operator's automatically detected IPv4 during installation or recovery."
  type        = bool
  default     = true
}
