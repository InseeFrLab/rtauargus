# Regression tests for the three INSEE bug-report examples that fail on
# the native engine but succeed in INSEE's own rtauargus (legacy
# tau-ARGUS 4.x core).
#
#   case 1: datatest1, 4-dim table with 114 primary-suppressed cells,
#           including zero-value freq-1 cells.
#           Legacy: runs to completion.
#           Native (before fix): "AHiTaS failed (code 7002:
#           JJ-routines: error in LPSOLVER)"
#   case 2: turnover_act_size, ACTIVITY hierarchy x SIZE.
#           Legacy: runs to completion.
#           Native (before fix): "AHiTaS failed (code 5009: Problem
#           may be infeasible: lower- and upperbound both equal
#           infinity)"
#   case 3: turnover_nuts_size aggregated to a single NUTS dimension
#           (1-dim table with one hierarchical variable).
#           Legacy: runs to completion.
#           Native (before fix): "AHiTaS failed (code 5006: HiTaS:
#           no variables found)"
#
# The contract pinned here is the legacy behavior: the batch completes,
# the a priori secrets stay secret, and the published values are
# finite.

out_dir <- tempfile("rta_insee_repro_")
dir.create(out_dir)
on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

test_that("datatest1 completes (INSEE 7002)", {
  data(datatest1)
  dir <- file.path(out_dir, "simple")
  res <- tab_rtauargus(
    tabular = datatest1, files_name = "repro1", dir_name = dir,
    explanatory_vars = c("A10", "treff", "type_distrib", "cj"),
    totcode = rep("Total", 4),
    secret_var = "is_secret_prim",
    value = "pizzas_tot_abs", freq = "nb_obs_rnd",
    verbose = FALSE
  )
  st <- table(res$Status)
  # the 114 a priori secrets stay secret
  expect_equal(st[["B"]], 114L)
  v <- res[res$Status == "V", "pizzas_tot_abs"]
  expect_true(all(is.finite(v)))
  expect_true(file.exists(file.path(dir, "repro1.csv")))
})

test_that("turnover_act_size completes (INSEE 5009)", {
  data(turnover_act_size)
  data(activity_corr_table)
  dir <- file.path(out_dir, "act")
  hrc_act <- write_hrc2(activity_corr_table,
                        file_name = file.path(dir, "hrc_act"))
  tab <- turnover_act_size
  tab$is_secret_freq <- tab$N_OBS > 0 & tab$N_OBS < 3
  tab$is_secret_dom <- ifelse(tab$MAX == 0, FALSE, tab$MAX / tab$TOT > 0.85)
  tab$is_secret_prim <- tab$is_secret_freq | tab$is_secret_dom
  res <- tab_rtauargus(
    tabular = tab, files_name = "repro3", dir_name = dir,
    explanatory_vars = c("ACTIVITY", "SIZE"),
    hrc = c(ACTIVITY = hrc_act),
    totcode = c(ACTIVITY = "Total", SIZE = "Total"),
    secret_var = "is_secret_prim",
    value = "TOT", freq = "N_OBS",
    verbose = FALSE
  )
  nsec <- sum(tab$is_secret_prim)
  st <- table(res$Status)
  expect_equal(st[["B"]], nsec)
  v <- res[res$Status == "V", "TOT"]
  expect_true(all(is.finite(v)))
  expect_true(file.exists(file.path(dir, "repro3.csv")))
})

test_that("1-dim NUTS table completes (INSEE 5006)", {
  data(turnover_nuts_size)
  data(nuts23_fr_corr_table)
  dir <- file.path(out_dir, "nuts")
  hrc_nuts <- write_hrc2(nuts23_fr_corr_table,
                         file.path(dir, "hrc_nuts"))
  sub <- turnover_nuts_size[
    turnover_nuts_size$SIZE != "Total" &
      turnover_nuts_size$NUTS != "Total", c("NUTS", "N_OBS", "TOT", "MAX")]
  agg <- aggregate(cbind(N_OBS, TOT, MAX) ~ NUTS, sub, sum)
  gt <- turnover_nuts_size[
    turnover_nuts_size$NUTS == "Total" &
      turnover_nuts_size$SIZE == "Total", c("NUTS", "N_OBS", "TOT", "MAX")]
  agg <- rbind(agg, gt)
  agg$is_secret_freq <- agg$N_OBS > 0 & agg$N_OBS < 3
  agg$is_secret_dom <- ifelse(agg$MAX == 0, FALSE, agg$MAX / agg$TOT > 0.85)
  agg$is_secret_prim <- agg$is_secret_freq | agg$is_secret_dom
  res <- tab_rtauargus(
    tabular = agg, files_name = "repro4", dir_name = dir,
    explanatory_vars = c("NUTS"),
    hrc = c(NUTS = hrc_nuts),
    totcode = c(NUTS = "Total"),
    secret_var = "is_secret_prim",
    value = "TOT", freq = "N_OBS",
    verbose = FALSE
  )
  nsec <- sum(agg$is_secret_prim)
  st <- table(res$Status)
  expect_equal(st[["B"]], nsec)
  v <- res[res$Status == "V", "TOT"]
  expect_true(all(is.finite(v)))
  expect_true(file.exists(file.path(dir, "repro4.csv")))
})
