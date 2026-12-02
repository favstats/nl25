# An incomplete pair can retain a verified previous publication. Unexpected
# HTTP, parser, render and filesystem errors still propagate and fail the job.
state <- tryCatch({
  source("start.R")
  "refreshed"
}, targeting_release_incomplete = function(e) {
  message("::warning::", conditionMessage(e))
  "held"
})
output <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(output)) cat("state=", state, "\n", file = output, append = TRUE, sep = "")
