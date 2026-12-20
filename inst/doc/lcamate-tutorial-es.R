## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 3.8,
                      dev = "png", dpi = 96)
library(lcamate)
ext <- function(...) system.file("extdata", ..., package = "lcamate")

## ----data---------------------------------------------------------------------
ex <- read.csv(ext("cup_exchanges.csv"))
cf <- read.csv(ext("cup_cf.csv"))
head(ex[, c("type", "input", "output", "amount", "utype", "scale")], 8)
cf

## ----model--------------------------------------------------------------------
m <- lca_model(ex, cf)
m

## ----scores-------------------------------------------------------------------
a <- lca_calc(m, c(serving_disposable = 1), "GWP100")
b <- lca_calc(m, c(serving_reusable = 1), "GWP100")
c(disposable = a$score, reusable = b$score)

## ----contrib------------------------------------------------------------------
lca_contrib(b, n = 5)
plot_contributions(b, n = 5)

## ----mc-----------------------------------------------------------------------
x <- lca_mc(m, c(serving_reusable = 1), "GWP100", n = 500, seed = 1, keep_draws = TRUE)
lca_mc_summary(x)
lca_mc_error(unclass(x)[, 1], target_rel = 0.01)[c("n", "rel_se", "n_needed")]

## ----coverage-----------------------------------------------------------------
lca_uncertainty_coverage(m, c(serving_reusable = 1), "GWP100")

## ----sens---------------------------------------------------------------------
lca_sens(x, top = 4)

## ----compare------------------------------------------------------------------
cmp <- lca_compare(m, c(serving_reusable = 1), c(serving_disposable = 1), "GWP100",
                   n = 500, seed = 1)
lca_compare_summary(cmp)[, c("mean_diff", "diff_lower", "diff_upper", "prob_a_lower")]
plot_compare(cmp)

## ----uses---------------------------------------------------------------------
score_reusable <- function(uses)
  lca_calc(lca_scale(m, "cup_reusable", "serving_reusable", 30 / uses),
           c(serving_reusable = 1), "GWP100")$score
uses <- c(5, 10, 20, 30, 50)
data.frame(uses = uses,
           reusable = vapply(uses, score_reusable, 0),
           disposable = a$score)

## ----doe----------------------------------------------------------------------
design <- lca_doe_design(list(uses = c(10, 50), wash = c(0.5, 1.5), grid = c(0.5, 1.5)))
fun <- function(mm, lv) {
  mm <- lca_scale(mm, "cup_reusable", "serving_reusable", 30 / lv$uses)
  mm <- lca_scale(mm, "electricity", "washing", lv$wash)
  lca_scale(mm, "CO2", "electricity", lv$grid)
}
run <- lca_doe_run(m, design, fun, c(serving_reusable = 1, serving_disposable = -1),
                   "GWP100", n = 200, seed = 1)
eff <- lca_doe_effects(run)
eff
plot_effects(eff)

## ----plain--------------------------------------------------------------------
plain <- m
plain$ex$utype <- NULL
lca_uncertainty_coverage(plain, c(serving_reusable = 1), "GWP100")[c("share_bio_contribution")]

## ----pedigree-----------------------------------------------------------------
scores <- data.frame(output = c("cup_reusable", "plastic"),
                     reliability = 3, completeness = 3, temporal = 2,
                     geographical = 2, technological = 2)
sc <- lca_pedigree_scenario(plain, lca_pedigree(plain, scores))
sc
lca_uncertainty_coverage(sc, c(serving_reusable = 1), "GWP100")[c("share_bio_contribution", "share_bio_scenario")]

## ----report, eval = FALSE-----------------------------------------------------
# lca_report(m, c(serving_reusable = 1), n = 500,
#            title = "Vaso reutilizable (datos ilustrativos)",
#            goal = "Ejemplo de enseñanza con datos inventados.",
#            assumptions = "Todos los valores del inventario son inventados.",
#            file = "informe-vaso.html")

