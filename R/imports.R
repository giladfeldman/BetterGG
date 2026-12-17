# ggstatsplot stays in Depends, not imported: library(BetterGG) attaches it,
# and the wrappers call it with ggstatsplot::. R CMD check's NOTE "Package in
# Depends field not imported from: 'ggstatsplot'" is expected for this design.
NULL
