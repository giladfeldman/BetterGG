# Plots drawn while testing go to a null device, so no Rplots.pdf is left in
# tests/testthat (the default device of a non-interactive session writes one).
local({
  old <- options(device = function(...) grDevices::pdf(NULL, ...))
  withr::defer(options(old), testthat::teardown_env())
})
