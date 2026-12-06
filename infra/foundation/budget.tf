resource "oci_budget_budget" "tenancy" {
  compartment_id = var.tenancy_ocid
  display_name   = "FreeTier"
  description    = "Free Tier budget to avoid spending without knowing what I am doing"
  amount         = 1
  reset_period   = "MONTHLY"
  target_type    = "COMPARTMENT"
  targets        = [var.tenancy_ocid]
}

resource "oci_budget_alert_rule" "actual" {
  budget_id      = oci_budget_budget.tenancy.id
  display_name   = "actual-spend"
  type           = "ACTUAL"
  threshold_type = "ABSOLUTE"
  threshold      = 0.1
  recipients     = var.budget_alert_email
}

resource "oci_budget_alert_rule" "forecast" {
  budget_id      = oci_budget_budget.tenancy.id
  display_name   = "forecast-spend"
  type           = "FORECAST"
  threshold_type = "ABSOLUTE"
  threshold      = 1
  recipients     = var.budget_alert_email
}
