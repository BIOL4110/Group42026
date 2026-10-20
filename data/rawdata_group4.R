library(rfishbase)
library(dplyr)

## raw unfiltered data

spec <- fb_tbl("species")
mat <- fb_tbl("maturity")
fec <- fb_tbl("fecundity")

spec
mat
fec
