## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 3.8,
                      dev = "png", dpi = 96)
library(lcamate)
ext <- function(...) system.file("extdata", ..., package = "lcamate")
short <- function(x, n = 48) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "…"), x)

## ----mini---------------------------------------------------------------------
m_mini <- read_uslci(ext("uslci_mini"))
m_mini
str(m_mini$report)

## ----completeness-------------------------------------------------------------
info <- m_mini$info
info$name <- short(info$name, 40)
info[order(info$completeness), c("name", "n_tech", "n_linked", "completeness")]

## ----subgraph-----------------------------------------------------------------
procs <- read.csv(ext("uslci_subgraph_processes.csv"), stringsAsFactors = FALSE)
m <- read_lca_csv(ext("uslci_subgraph_exchanges.csv"), ext("uslci_subgraph_cf.csv"),
                  processes = procs$process)
m
labels <- setNames(procs$name, procs$process)

## ----olca---------------------------------------------------------------------
ref <- read.csv(ext("uslci_subgraph_openlca_gwp.csv"), stringsAsFactors = FALSE)
scores <- lca_scores(m, "GWP100")
cmp <- data.frame(
  process = short(ref$name, 55),
  lcamate = unname(scores[ref$pid]),
  openLCA = ref$gwp_olca)
rel <- abs(cmp$lcamate - cmp$openLCA) / abs(cmp$openLCA)
cmp$rel_diff <- formatC(rel, format = "e", digits = 1)
knitr::kable(cmp, digits = c(NA, 8, 8, NA), format.args = list(scientific = FALSE),
             caption = "GWP100 per unit of reference flow (kg CO2-eq, simplified method).")

## ----contrib------------------------------------------------------------------
pid <- ref$pid[grepl("Extrusion", ref$name)][1]
res <- lca_calc(m, setNames(1, pid), "GWP100")
res$score
lca_contrib(res, n = 5, labels = setNames(short(procs$name, 50), procs$process))

## ----contrib-plot-------------------------------------------------------------
plot_contributions(res, n = 6, labels = setNames(short(procs$name, 50), procs$process))

## ----allscores----------------------------------------------------------------
s <- lca_scores(m, "GWP100")
mix <- grepl("^Electricity; at grid; consumption mix", labels[names(s)])
s <- sort(s[mix], decreasing = TRUE)
head(data.frame(process = unname(short(labels[names(s)], 60)), GWP100_per_MJ = unname(s)), 5)

## ----brightway----------------------------------------------------------------
ex <- read.csv(ext("toy_exchanges.csv")); cf <- read.csv(ext("toy_cf.csv"))
mt <- lca_model(ex, cf)
det <- read.csv(ext("toy_brightway_det.csv"))
mats <- lca_matrices(mt)
d <- unique(det$demand)
rel <- vapply(d, function(x) {
  r <- lca_calc(mt, setNames(as.numeric(sub("^.*x", "", x)), sub("x[0-9]+$", "", x)), "GWP100", mats)
  b <- det$value[det$demand == x & det$quantity == "GWP100"]
  abs(r$score - b) / abs(b)
}, 0)
data.frame(n_demands = length(d), max_relative_difference = max(rel))

## ----unc-read-----------------------------------------------------------------
m_unc <- read_uslci(ext("uslci_unc"))
str(m_unc$report$uncertainty)

## ----unc-cov------------------------------------------------------------------
# The fixture has no climate-relevant flows, so an illustrative method is used:
# the mass of all elementary flows (every factor equal to 1).
m_unc$C <- list(emitted_mass = setNames(rep(1, length(m_unc$flows)), m_unc$flows))
p_corn <- m_unc$processes[m_unc$info$name == "Corn wet milling; operations"]
p_alum <- m_unc$processes[grepl("^Potassium sulphate", m_unc$info$name)]
unlist(lca_uncertainty_coverage(m_unc, setNames(1, p_corn), "emitted_mass"))
unlist(lca_uncertainty_coverage(m_unc, setNames(1, p_alum), "emitted_mass"))

## ----unc-mc-------------------------------------------------------------------
x_unc <- suppressWarnings(
  lca_mc(m_unc, setNames(1, p_alum), "emitted_mass", n = 500, seed = 1))
lca_mc_summary(x_unc)

## ----mc-----------------------------------------------------------------------
x <- lca_mc(mt, c(product = 1), "GWP100", n = 500, seed = 1, keep_draws = TRUE)
lca_mc_summary(x)
lca_mc_error(unclass(x)[, 1], target_rel = 0.01)[c("n", "rel_se", "n_needed")]

## ----mc-plot------------------------------------------------------------------
plot_mc(x)

## ----sens---------------------------------------------------------------------
lca_sens(x, top = 4)

## ----compare------------------------------------------------------------------
paired   <- lca_compare(mt, c(product = 1), c(product = 1.1), "GWP100", n = 500, seed = 1)
unpaired <- lca_compare(mt, c(product = 1), c(product = 1.1), "GWP100", n = 500, seed = 1,
                        paired = FALSE)
rbind(paired = lca_compare_summary(paired), unpaired = lca_compare_summary(unpaired))[
  , c("mean_diff", "diff_lower", "diff_upper", "prob_a_lower")]

## ----compare-plot-------------------------------------------------------------
plot_compare(paired)

## ----doe----------------------------------------------------------------------
design <- lca_doe_design(list(steel = c(1, 2), gas = c(1, 3)))
fun <- function(m, lv) lca_scale(lca_scale(m, "steel", "product", lv$steel),
                                 "gas", "elec", lv$gas)
run <- lca_doe_run(mt, design, fun, c(product = 1), "GWP100", n = 300, seed = 1)
eff <- lca_doe_effects(run)
eff

## ----doe-plot-----------------------------------------------------------------
plot_effects(eff)

## ----doe-exp------------------------------------------------------------------
d2 <- lca_doe_design(list(A = c(0, 1), B = c(0, 1)), replicates = 3)
set.seed(7)
X <- attr(d2, "coded")
y <- 10 + 2 * X[, "A"] + rnorm(nrow(X), sd = 0.3)   # synthetic, not data
lca_doe_effects(d2, y)

## ----gwp----------------------------------------------------------------------
mg <- lca_method_gwp(m_mini, "AR6", ch4 = "fossil")
mg$method_report[, c("category", "n_flows_matched", "share_flows_matched")]

## ----method-------------------------------------------------------------------
mm <- read_olca_method(ext("olca_method_mini"), m_mini, method = "method A")
mm$method_report[, c("category", "n_factors", "n_flows_matched", "skipped_formula",
                     "skipped_unit", "skipped_property")]

## ----traci22, eval = FALSE----------------------------------------------------
# m <- read_uslci("path/to/uslci")                # keeps the CAS number of each flow
# m <- read_traci("path/to/TRACI_2_2.xlsx", m)    # needs the readxl package
# m$method_report                                 # factors and flows matched per category
# m$traci_report                                  # matches by CAS and by name

## ----check, eval = FALSE------------------------------------------------------
# lca_check(m)
# lca_check(m, demand = c("my process id" = 1), method = "Global warming")

## ----session------------------------------------------------------------------
sessionInfo()

