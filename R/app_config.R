#' @include app_init.R
NULL

FIT_THRESHOLDS <- list(
  cfi_good          = 0.95,
  cfi_acceptable    = 0.90,
  rmsea_good        = 0.06,
  rmsea_acceptable  = 0.08,
  srmr_good         = 0.08,
  srmr_acceptable   = 0.10
)

MI_THRESHOLD          <- 10
MAX_MI_ITER           <- 10
MISSING               <- "pairwise"
DEFAULT_MODSEM_METHOD <- "qml"
ORDINAL_MAX_UNIQUE    <- 7
