## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(lcamate)
ext <- function(...) system.file("extdata", ..., package = "lcamate")

## ----check--------------------------------------------------------------------
m <- lca_model(read.csv(ext("cup_exchanges.csv")), read.csv(ext("cup_cf.csv")))
c(disposable = lca_calc(m, c(serving_disposable = 1), "GWP100")$score,
  reusable   = lca_calc(m, c(serving_reusable = 1),   "GWP100")$score)

