# ============================================================ #
# Tool:         utils
# Description:  Internal helpers
# Flode Module: reach.validate
# Author:       Forecasting and Warning Team
# Created:      2026-12-23
# Tier:         TBC
# Inputs:       None
# Outputs:      None
# Dependencies: None
# ============================================================ #

# Stops with a plain message, and no call, unless the condition is TRUE.
.check <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
  invisible(TRUE)
}
