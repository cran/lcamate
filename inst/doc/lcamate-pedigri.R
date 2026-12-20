## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 3.8,
                      dev = "png", dpi = 96)
library(lcamate)
ext <- function(...) system.file("extdata", ..., package = "lcamate")

## ----modelo-------------------------------------------------------------------
ex <- read.csv(ext("toy_exchanges.csv"))[, c("type", "input", "output", "amount")]
cf <- read.csv(ext("toy_cf.csv"))
m  <- lca_model(ex, cf)
m

## ----cobertura0---------------------------------------------------------------
lca_uncertainty_coverage(m, c(product = 1), "GWP100")

## ----puntajes-----------------------------------------------------------------
puntajes <- data.frame(
  output        = c("steel", "gas",  "steel"),
  input         = c(NA,      NA,     "CO2"),
  reliability   = c(2,       3,      4),
  completeness  = c(1,       3,      1),
  temporal      = c(2,       2,      2),
  geographical  = c(1,       3,      1),
  technological = c(3,       2,      3))
ped <- lca_pedigree(m, puntajes)
ped

## ----resumen------------------------------------------------------------------
lca_pedigree_summary(m, ped, c(product = 1), "GWP100")

## ----escenario----------------------------------------------------------------
esc <- lca_pedigree_scenario(m, ped)
esc
esc$scenario[c("n_applied", "n_not_scored", "n_nonpositive", "n_kept_documented")]

## ----cobertura1---------------------------------------------------------------
lca_uncertainty_coverage(esc, c(product = 1), "GWP100")

## ----mc-escenario-------------------------------------------------------------
x <- lca_mc(esc, c(product = 1), "GWP100", n = 500, seed = 1)
lca_mc_summary(x)

## ----uslci--------------------------------------------------------------------
mu <- read_uslci(ext("uslci_unc"))
mu$C <- list(emitted_mass = setNames(rep(1, length(mu$flows)), mu$flows))
p  <- mu$processes[grepl("^Potassium sulphate", mu$info$name)]
pu <- lca_pedigree(mu, data.frame(output = p, reliability = 3, completeness = 2,
                                  temporal = 3, geographical = 3, technological = 2))
pu
lca_pedigree_summary(mu, pu, setNames(1, p), "emitted_mass")

## ----uslci-esc----------------------------------------------------------------
mue <- lca_pedigree_scenario(mu, pu)
mue$scenario[c("n_applied", "n_kept_documented", "n_nonpositive")]
lca_uncertainty_coverage(mue, setNames(1, p), "emitted_mass")

## ----uslci-mc-----------------------------------------------------------------
xd <- suppressWarnings(lca_mc(mu,  setNames(1, p), "emitted_mass", n = 500, seed = 1))
xe <- suppressWarnings(lca_mc(mue, setNames(1, p), "emitted_mass", n = 500, seed = 1))
rbind(documentado = lca_mc_summary(xd)[c("mean", "sd", "cv", "q2.5", "q97.5")],
      con_escenario = lca_mc_summary(xe)[c("mean", "sd", "cv", "q2.5", "q97.5")])

