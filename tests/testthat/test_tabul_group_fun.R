# Tests for R/tabul_group_fun.R
#
# Functions covered (source: R/tabul_group_fun.R):
#   - all_croisements                (internal)
#   - tabul_group_dt                 (internal)
#   - tabul_group_all_margins        (internal)
#   - tabulate_micro_data            (exported)
#
# testthat, third edition (the context() function is deprecated and not used).
# Internal functions are accessed via rtauargus:::xxx; the exported one via
# rtauargus::tabulate_micro_data.
#
# The datasets are built by local functions (mk_df, mk_df_hrc1, mk_df_hrc2)
# that return a fresh data.table on every call: tabul_group_dt and
# tabulate_micro_data MUTATE their argument (adding `ponderation`, `nb_obs`,
# setDT), so reusing the same object across test_that would skew the results.

mk_df <- function() {
  data.table::data.table(
    A  = c("a1", "a1", "a2", "a2", "a1", "a2"),
    B  = c("b1", "b2", "b1", "b2", "b2", "b1"),
    W  = c(1, 2, 3, 4, 5, 6),
    R  = c(10, 20, 30, 40, 50, 60),
    R2 = c(100, 200, 300, 400, 500, 600)
  )
}

mk_df_hrc1 <- function() {
  data.table::data.table(
    A10  = c("a1", "a1", "a2", "a2", "a1", "a2"),
    A21  = c("x1", "x2", "x1", "x2", "x2", "x1"),
    SIZE = c("s1", "s2", "s1", "s2", "s2", "s1"),
    W    = c(1, 2, 3, 4, 5, 6),
    R    = c(10, 20, 30, 40, 50, 60)
  )
}

mk_df_hrc2 <- function() {
  data.table::data.table(
    A10  = c("a1", "a2"),
    A21  = c("x1", "x1"),
    B10  = c("b1", "b2"),
    B21  = c("y1", "y2"),
    SIZE = c("s1", "s2"),
    W    = c(1, 3),
    R    = c(10, 30)
  )
}


# ---------------------------------------------------------------------------
# all_croisements
# ---------------------------------------------------------------------------

test_that("all_croisements(empty vector) returns list(\"\")", {
  res <- rtauargus:::all_croisements(character(0))
  expect_length(res, 1)
  expect_equal(res, list(""))
})

test_that("all_croisements(1 variable) returns list(var, \"\")", {
  res <- rtauargus:::all_croisements("A")
  expect_length(res, 2)
  expect_equal(res, list("A", ""))
})

test_that("all_croisements(3 variables) returns the exact expected order", {
  res <- rtauargus:::all_croisements(c("A", "B", "C"))
  expect_length(res, 8)
  expect_equal(
    res,
    list(
      "A", "B", "C",
      c("A", "B"), c("A", "C"), c("B", "C"),
      c("A", "B", "C"),
      ""
    )
  )
})


# ---------------------------------------------------------------------------
# tabul_group_dt
# ---------------------------------------------------------------------------

test_that("tabul_group_dt group=A pond=W resp=R returns the weighted margins", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 2L)
  expect_equal(unclass(res$A), c("a1", "a2"))
  expect_equal(unclass(res$B), c("Ensemble", "Ensemble"))
  expect_equal(unclass(res$nb_obs), c(8, 13))
  expect_equal(unclass(res$R_tot), c(300, 610))
  expect_equal(unclass(res$R_max), c(50, 60))
})

test_that("tabul_group_dt group=NULL (overall margin, no weight/response) returns 1 row", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = NULL,
    pond_var = NULL,
    exten_var = c("A", "B"),
    resp_var = NULL
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs"))
  expect_equal(nrow(res), 1L)
  expect_equal(unclass(res$A), "Ensemble")
  expect_equal(unclass(res$B), "Ensemble")
  expect_equal(unclass(res$nb_obs), 6)
})

test_that("tabul_group_dt group=c(A,B) (cross-tabulation, pond=W resp=R) returns 4 rows", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = c("A", "B"),
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 4L)
  expect_equal(unclass(res$A), c("a1", "a1", "a2", "a2"))
  expect_equal(unclass(res$B), c("b1", "b2", "b1", "b2"))
  expect_equal(unclass(res$nb_obs), c(1, 7, 9, 4))
  expect_equal(unclass(res$R_tot), c(10, 290, 450, 160))
  expect_equal(unclass(res$R_max), c(10, 50, 60, 40))
})

test_that("tabul_group_dt marge_label=ALL overrides the margin label", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = NULL,
    pond_var = NULL,
    exten_var = c("A", "B"),
    resp_var = NULL,
    marge_label = "ALL"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs"))
  expect_equal(nrow(res), 1L)
  expect_equal(unclass(res$A), "ALL")
  expect_equal(unclass(res$B), "ALL")
  expect_equal(unclass(res$nb_obs), 6)
})

test_that("tabul_group_dt tolerates NA in the response variable (na.rm)", {
  df_na <- mk_df()
  df_na[3, R := NA]
  res <- rtauargus:::tabul_group_dt(
    df = df_na,
    group_var = "A",
    pond_var = NULL,
    exten_var = c("A", "B"),
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 2L)
  expect_equal(unclass(res$A), c("a1", "a2"))
  expect_equal(unclass(res$B), c("Ensemble", "Ensemble"))
  expect_equal(unclass(res$nb_obs), c(3, 3))
  expect_equal(unclass(res$R_tot), c(80, 100))
  expect_equal(unclass(res$R_max), c(50, 60))
})


# ---------------------------------------------------------------------------
# tabul_group_all_margins
# ---------------------------------------------------------------------------

test_that("tabul_group_all_margins without weight/response returns 9 rows (c A, B)", {
  res <- rtauargus:::tabul_group_all_margins(
    df = mk_df(),
    cat_var = c("A", "B"),
    pond_var = NULL,
    resp_var = NULL
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs"))
  expect_equal(nrow(res), 9L)
  expect_equal(unclass(res$A), c("a1", "a2", "Total", "Total", "a1", "a1", "a2", "a2", "Total"))
  expect_equal(unclass(res$B), c("Total", "Total", "b1", "b2", "b1", "b2", "b1", "b2", "Total"))
  expect_equal(unclass(res$nb_obs), c(3, 3, 3, 3, 1, 2, 2, 1, 6))
})

test_that("tabul_group_all_margins pond=W resp=R returns 9 weighted rows", {
  res <- rtauargus:::tabul_group_all_margins(
    df = mk_df(),
    cat_var = c("A", "B"),
    pond_var = "W",
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 9L)
  expect_equal(unclass(res$A), c("a1", "a2", "Total", "Total", "a1", "a1", "a2", "a2", "Total"))
  expect_equal(unclass(res$B), c("Total", "Total", "b1", "b2", "b1", "b2", "b1", "b2", "Total"))
  expect_equal(unclass(res$nb_obs), c(8, 13, 10, 11, 1, 7, 9, 4, 21))
  expect_equal(unclass(res$R_tot), c(300, 610, 460, 450, 10, 290, 450, 160, 910))
  expect_equal(unclass(res$R_max), c(50, 60, 60, 50, 10, 50, 60, 40, 60))
})


# ---------------------------------------------------------------------------
# tabulate_micro_data
# ---------------------------------------------------------------------------

test_that("tabulate_micro_data without hrc (c A, B, pond W, resp R) = all_margins", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = c("A", "B"),
    hrc_vars = NULL,
    weight_var = "W",
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 9L)
  expect_equal(unclass(res$A), c("a1", "a2", "Total", "Total", "a1", "a1", "a2", "a2", "Total"))
  expect_equal(unclass(res$B), c("Total", "Total", "b1", "b2", "b1", "b2", "b1", "b2", "Total"))
  expect_equal(unclass(res$nb_obs), c(8, 13, 10, 11, 1, 7, 9, 4, 21))
  expect_equal(unclass(res$R_tot), c(300, 610, 460, 450, 10, 290, 450, 160, 910))
  expect_equal(unclass(res$R_max), c(50, 60, 60, 50, 10, 50, 60, 40, 60))
})

test_that("tabulate_micro_data without hrc (c A, resp c R R2) returns 3 multi-response rows", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = "A",
    hrc_vars = NULL,
    weight_var = "W",
    resp_var = c("R", "R2")
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "nb_obs", "R_tot", "R2_tot", "R_max", "R2_max"))
  expect_equal(nrow(res), 3L)
  expect_equal(unclass(res$A), c("a1", "a2", "Total"))
  expect_equal(unclass(res$nb_obs), c(8, 13, 21))
  expect_equal(unclass(res$R_tot), c(300, 610, 910))
  expect_equal(unclass(res$R2_tot), c(3000, 6100, 9100))
  expect_equal(unclass(res$R_max), c(50, 60, 60))
  expect_equal(unclass(res$R2_max), c(500, 600, 600))
})

test_that("tabulate_micro_data with a simple hrc (ACTIVITY) returns 13 rows", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df_hrc1(),
    cat_vars = "SIZE",
    hrc_vars = list(ACTIVITY = c("A10", "A21")),
    weight_var = "W",
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("ACTIVITY", "SIZE", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 13L)
  expect_true("ACTIVITY" %in% names(res))
  # The first 8 rows correspond to the first hierarchical variable A10.
  expect_equal(unclass(res$ACTIVITY), c("a1", "a2", "Total", "Total", "a1", "a1", "a2", "a2",
                                        "Total", "x1", "x2", "x1", "x2"))
  expect_equal(unclass(res$SIZE), c("Total", "Total", "s1", "s2", "s1", "s2", "s1", "s2",
                                    "Total", "Total", "Total", "s1", "s2"))
  expect_equal(unclass(res$nb_obs), c(8, 13, 10, 11, 1, 7, 9, 4, 21, 10, 11, 10, 11))
  expect_equal(unclass(res$R_tot), c(300, 610, 460, 450, 10, 290, 450, 160, 910, 460, 450, 460, 450))
  expect_equal(unclass(res$R_max), c(50, 60, 60, 50, 10, 50, 60, 40, 60, 60, 50, 60, 50))
})

test_that("tabulate_micro_data with a multi-sheet hrc returns 26 rows ACTIVITY1/2", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df_hrc2(),
    cat_vars = "SIZE",
    hrc_vars = list(ACTIVITY = list(c("A10", "A21"), c("B10", "B21"))),
    weight_var = "W",
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("ACTIVITY1", "ACTIVITY2", "SIZE", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 26L)
  expect_true("ACTIVITY1" %in% names(res))
  expect_true("ACTIVITY2" %in% names(res))
  expect_false("ACTIVITY" %in% names(res))
})

# ---------------------------------------------------------------------------
# max_contributors
# ---------------------------------------------------------------------------

test_that("topn_max_vals returns the n largest values, padded with NA", {
  expect_equal(rtauargus:::topn_max_vals(c(3, 1, 2), 2), c(3, 2))
  expect_equal(rtauargus:::topn_max_vals(c(NA_real_, 5, NA_real_), 2), c(5, NA_real_))
  expect_equal(rtauargus:::topn_max_vals(numeric(0), 3), rep(NA_real_, 3))
  expect_equal(rtauargus:::topn_max_vals(c(7, 2, 9), 1), 9)
  expect_equal(rtauargus:::topn_max_vals(c(1, NA_real_, 2), 3), c(2, 1, NA_real_))
})

test_that("tabul_group_dt with max_contributors=1 returns the same as before (non-regression)", {
  res1 <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R"
  )
  res2 <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R",
    max_contributors = 1
  )
  expect_equal(res1, res2)
  expect_named(res1, c("A", "B", "nb_obs", "R_tot", "R_max"))
})

test_that("tabul_group_dt with max_contributors=2 adds R_sum_top2 only (no R_max)", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R",
    max_contributors = 2
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top2"))
  expect_false("R_max" %in% names(res))
  expect_equal(nrow(res), 2L)
  expect_equal(unclass(res$R_sum_top2), c(70, 100))
})

test_that("tabul_group_dt with max_contributors=2 and multiple response variables", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = c("R", "R2"),
    max_contributors = 2
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R2_tot", "R_sum_top2", "R2_sum_top2"))
  expect_false("R_max" %in% names(res))
  expect_false("R2_max" %in% names(res))
  expect_equal(unclass(res$R2_sum_top2), c(700, 1000))
})

test_that("tabul_group_dt with max_contributors=2 handles NA values", {
  d <- mk_df()
  d[3, R := NA_real_]  # 1 obs in group a1/b1 becomes NA
  res <- rtauargus:::tabul_group_dt(
    df = d,
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R",
    max_contributors = 2
  )
  expect_equal(unclass(res$R_sum_top2), c(70, 100))
})

test_that("tabul_group_dt with invalid max_contributors throws an error", {
  for (bad in list(0, -1, 1.5, "a", c(1, 2))) {
    expect_error(
      rtauargus:::tabul_group_dt(
        df = mk_df(),
        group_var = "A",
        pond_var = "W",
        exten_var = c("A", "B"),
        resp_var = "R",
        max_contributors = bad
      ),
      "max_contributors"
    )
  }
})

test_that("tabul_group_dt with max_contributors=3 adds R_sum_top3 only (no R_max, no R_sum_top2)", {
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = "R",
    max_contributors = 3
  )
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top3"))
  expect_false("R_max" %in% names(res))
  expect_false("R_sum_top2" %in% names(res))
  expect_equal(unclass(res$R_sum_top3), c(80, 130))
})

test_that("tabulate_micro_data with max_contributors=2 adds R_sum_top2 to all margins", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = c("A", "B"),
    hrc_vars = NULL,
    weight_var = "W",
    resp_var = "R",
    max_contributors = 2
  )
  expect_s3_class(res, "data.table")
  expect_equal(nrow(res), 9L)
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top2"))
  expect_false("R_max" %in% names(res))
  expect_equal(unclass(res$R_sum_top2), c(70, 100, 90, 90, NA, 70, 90, NA, 110))
})

test_that("tabulate_micro_data with max_contributors=2 and hrc variables", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df_hrc1(),
    cat_vars = "SIZE",
    hrc_vars = list(ACTIVITY = c("A10", "A21")),
    weight_var = "W",
    resp_var = "R",
    max_contributors = 2
  )
  expect_s3_class(res, "data.table")
  expect_equal(nrow(res), 13L)
  expect_true("R_sum_top2" %in% names(res))
  expect_false("R_max" %in% names(res))
  expect_equal(unclass(res[res$ACTIVITY == "Total" & res$SIZE == "Total", R_sum_top2]), 110)
})

test_that("tabulate_micro_data with invalid max_contributors throws an error", {
  for (bad in list(0, -1, 1.5, "a", c(1, 2))) {
    expect_error(
      rtauargus::tabulate_micro_data(
        df = mk_df(),
        cat_vars = "A",
        hrc_vars = NULL,
        weight_var = "W",
        resp_var = "R",
        max_contributors = bad
      ),
      "max_contributors"
    )
  }
})

# ---------------------------------------------------------------------------
# max_contributors - extended coverage for tabulate_micro_data
# ---------------------------------------------------------------------------

test_that("tabul_group_dt with max_contributors=3 and two responses: exact column order and values", {
  # mk_df, group by A, weighted by W, responses R and R2.
  #   a1: obs (R, W) = (10,1) (20,2) (50,5)
  #        R_tot  = 10*1 + 20*2 + 50*5 = 300
  #        R_sum_top3 = 50+20+10 = 80
  #   a2: obs (R, W) = (30,3) (40,4) (60,6)
  #        R_tot  = 90 + 160 + 360 = 610
  #        R_sum_top3 = 60+40+30 = 130
  #   R2 = R * 10, so R2_tot = R_tot * 10, etc.
  #   Only the <R>_sum_top3 columns are produced: no <R>_max, no <R>_sum_top2.
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = "W",
    exten_var = c("A", "B"),
    resp_var = c("R", "R2"),
    max_contributors = 3
  )
  expect_s3_class(res, "data.table")
  expect_named(
    res,
    c("A", "B", "nb_obs",
      "R_tot", "R2_tot",
      "R_sum_top3", "R2_sum_top3")
  )
  expect_false("R_max" %in% names(res))
  expect_false("R2_max" %in% names(res))
  expect_false("R_sum_top2" %in% names(res))
  expect_false("R2_sum_top2" %in% names(res))
  expect_equal(nrow(res), 2L)
  expect_equal(unclass(res$R_tot), c(300, 610))
  expect_equal(unclass(res$R2_tot), c(3000, 6100))
  expect_equal(unclass(res$R_sum_top3), c(80, 130))
  expect_equal(unclass(res$R2_sum_top3), c(800, 1300))
})

test_that("tabul_group_dt with max_contributors=3 and pond_var=NULL (unweighted)", {
  # mk_df, group by A, no weight.
  #   a1: R = (10, 20, 50): R_tot = 80, R_sum_top3 = 50+20+10 = 80
  #   a2: R = (30, 40, 60): R_tot = 130, R_sum_top3 = 60+40+30 = 130
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = "A",
    pond_var = NULL,
    exten_var = c("A", "B"),
    resp_var = "R",
    max_contributors = 3
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top3"))
  expect_false("R_max" %in% names(res))
  expect_false("R_sum_top2" %in% names(res))
  expect_equal(nrow(res), 2L)
  expect_equal(unclass(res$nb_obs), c(3, 3))
  expect_equal(unclass(res$R_tot), c(80, 130))
  expect_equal(unclass(res$R_sum_top3), c(80, 130))
})

test_that("tabul_group_dt with max_contributors=3, pond_var=NULL, crossed by A and B", {
  # mk_df, group by c("A","B"), no weight.
  #   a1/b1: R = (10)    -> 1 obs: R_sum_top3 = NA
  #   a1/b2: R = (20,50) -> 2 obs: R_sum_top3 = NA (not enough obs for n = 3)
  #   a2/b1: R = (30,60) -> 2 obs: R_sum_top3 = NA
  #   a2/b2: R = (40)    -> 1 obs: R_sum_top3 = NA
  res <- rtauargus:::tabul_group_dt(
    df = mk_df(),
    group_var = c("A", "B"),
    pond_var = NULL,
    exten_var = c("A", "B"),
    resp_var = "R",
    max_contributors = 3
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top3"))
  expect_false("R_max" %in% names(res))
  expect_false("R_sum_top2" %in% names(res))
  expect_equal(nrow(res), 4L)
  expect_equal(unclass(res$A), c("a1", "a1", "a2", "a2"))
  expect_equal(unclass(res$B), c("b1", "b2", "b1", "b2"))
  expect_equal(unclass(res$nb_obs), c(1, 2, 2, 1))
  expect_true(all(is.na(res$R_sum_top3)))
})

test_that("tabulate_micro_data with max_contributors=2 and weight_var=NULL returns unweighted values on all margins", {
  # mk_df, cat_vars c("A","B"), no weight, n=2.
  # Margins (in the order produced by all_croisements: A, B, A+B, grand total):
  #   A=a1 (margined B): R = (10,20,50)  -> R_sum_top2 = 70
  #   A=a2 (margined B): R = (30,40,60)  -> R_sum_top2 = 100
  #   B=b1 (margined A): R = (10,30,60)  -> R_sum_top2 = 90
  #   B=b2 (margined A): R = (20,50,40)  -> R_sum_top2 = 90
  #   a1/b1: R = (10)        -> 1 obs -> NA
  #   a1/b2: R = (20,50)     -> 2 obs -> 70
  #   a2/b1: R = (30,60)     -> 2 obs -> 90
  #   a2/b2: R = (40)        -> 1 obs -> NA
  #   Total/Total: R = (10,20,30,40,50,60) -> top2 = 60+50 = 110
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = c("A", "B"),
    hrc_vars = NULL,
    weight_var = NULL,
    resp_var = "R",
    max_contributors = 2
  )
  expect_s3_class(res, "data.table")
  expect_equal(nrow(res), 9L)
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top2"))
  expect_false("R_max" %in% names(res))
  expect_equal(unclass(res$R_sum_top2), c(70, 100, 90, 90, NA, 70, 90, NA, 110))
})

test_that("tabulate_micro_data with max_contributors=2 and a custom marge_label", {
  # mk_df, cat_vars c("A","B"), weighted, n=2, marge_label = "ENSEMBLE".
  # Margins (in the order produced by all_croisements: A, B, A+B, grand total):
  #   A=a1 (B=ENSEMBLE): R = (10,20,50)  -> R_sum_top2 = 70
  #   A=a2 (B=ENSEMBLE): R = (30,40,60)  -> R_sum_top2 = 100
  #   B=b1 (A=ENSEMBLE): R = (10,30,60)  -> R_sum_top2 = 90
  #   B=b2 (A=ENSEMBLE): R = (20,50,40)  -> R_sum_top2 = 90
  #   a1/b1: R = (10)        -> 1 obs -> NA
  #   a1/b2: R = (20,50)     -> 2 obs -> 70
  #   a2/b1: R = (30,60)     -> 2 obs -> 90
  #   a2/b2: R = (40)        -> 1 obs -> NA
  #   ENSEMBLE/ENSEMBLE: R = all -> R_sum_top2 = 110
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = c("A", "B"),
    hrc_vars = NULL,
    weight_var = "W",
    resp_var = "R",
    max_contributors = 2,
    marge_label = "ENSEMBLE"
  )
  expect_s3_class(res, "data.table")
  expect_equal(nrow(res), 9L)
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top2"))
  expect_false("R_max" %in% names(res))
  expect_equal(unclass(res$R_sum_top2), c(70, 100, 90, 90, NA, 70, 90, NA, 110))
  # The custom margin label is applied
  expect_true("ENSEMBLE" %in% unclass(res$A))
  expect_true("ENSEMBLE" %in% unclass(res$B))
  expect_equal(unclass(res[res$A == "a1" & res$B == "ENSEMBLE", R_sum_top2]), 70)
  expect_equal(unclass(res[res$A == "ENSEMBLE" & res$B == "ENSEMBLE", R_sum_top2]), 110)
})

test_that("tabulate_micro_data with max_contributors=2 on a multi-sheet hrc", {
  # mk_df_hrc2, cat_vars "SIZE", hrc ACTIVITY = list(c(A10,A21), c(B10,B21)), weighted, n=2.
  # Two observations: (a1, x1, b1, y1, s1, W=1, R=10) and (a2, x1, b2, y2, s2, W=3, R=30).
  # Every leaf cell has exactly 1 observation -> every leaf R_sum_top2 is NA.
  # Total/Total/Total pools both obs -> top2 = 30 + 10 = 40.
  res <- rtauargus::tabulate_micro_data(
    df = mk_df_hrc2(),
    cat_vars = "SIZE",
    hrc_vars = list(ACTIVITY = list(c("A10", "A21"), c("B10", "B21"))),
    weight_var = "W",
    resp_var = "R",
    max_contributors = 2
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("ACTIVITY1", "ACTIVITY2", "SIZE", "nb_obs", "R_tot", "R_sum_top2"))
  expect_false("R_max" %in% names(res))
  expect_equal(nrow(res), 26L)
  expect_equal(
    unclass(res[ACTIVITY1 == "Total" & ACTIVITY2 == "Total" & SIZE == "Total", R_sum_top2]),
    40
  )
  # Leaf a1/x1/s1: 1 obs -> NA
  expect_true(is.na(res[ACTIVITY1 == "a1" & ACTIVITY2 == "x1" & SIZE == "s1", R_sum_top2]))
  # Leaf a2/x1/s2: 1 obs -> NA
  expect_true(is.na(res[ACTIVITY1 == "a2" & ACTIVITY2 == "x1" & SIZE == "s2", R_sum_top2]))
})

# ---------------------------------------------------------------------------
# weight_var deprecation
# ---------------------------------------------------------------------------

test_that("tabulate_micro_data with pond_var works but emits a deprecation warning", {
  res <- expect_warning(
    rtauargus::tabulate_micro_data(
      df = mk_df(),
      cat_vars = c("A", "B"),
      hrc_vars = NULL,
      pond_var = "W",
      resp_var = "R"
    ),
    class = "lifecycle_warning_deprecated"
  )
  # Verify the result is correct (same as the existing test)
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 9L)
  expect_equal(unclass(res$nb_obs), c(8, 13, 10, 11, 1, 7, 9, 4, 21))
  expect_equal(unclass(res$R_tot), c(300, 610, 460, 450, 10, 290, 450, 160, 910))
  expect_equal(unclass(res$R_max), c(50, 60, 60, 50, 10, 50, 60, 40, 60))
})

test_that("tabulate_micro_data with both pond_var and weight_var throws an error", {
  expect_error(
    rtauargus::tabulate_micro_data(
      df = mk_df(),
      cat_vars = "A",
      hrc_vars = NULL,
      pond_var = "W",
      weight_var = "W",
      resp_var = "R"
    ),
    "both specified"
  )
})

test_that("tabulate_micro_data with weight_var emits no deprecation warning", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = c("A", "B"),
    hrc_vars = NULL,
    weight_var = "W",
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 9L)
  expect_equal(unclass(res$nb_obs), c(8, 13, 10, 11, 1, 7, 9, 4, 21))
  expect_equal(unclass(res$R_tot), c(300, 610, 460, 450, 10, 290, 450, 160, 910))
  expect_equal(unclass(res$R_max), c(50, 60, 60, 50, 10, 50, 60, 40, 60))
})

test_that("tabulate_micro_data with pond_var=NULL and weight_var=NULL emits no warning", {
  res <- expect_no_warning(
    rtauargus::tabulate_micro_data(
      df = mk_df(),
      cat_vars = "A",
      hrc_vars = NULL,
      pond_var = NULL,
      weight_var = NULL,
      resp_var = "R"
    )
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 3L)
  # No deprecation warning is emitted when both are NULL.
})

test_that("tabulate_micro_data with weight_var = NULL is unweighted and silent", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = "A",
    hrc_vars = NULL,
    weight_var = NULL,
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("A", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 3L)
  # Unweighted values: a1 -> 3 obs, R_tot = 10 + 20 + 50 = 80
  expect_equal(unclass(res$nb_obs), c(3, 3, 6))
  expect_equal(unclass(res$R_tot), c(80, 130, 210))
  expect_equal(unclass(res$R_max), c(50, 60, 60))
})

test_that("tabulate_micro_data with weight_var and max_contributors=2 works silently", {
  res <- expect_no_warning(rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = c("A", "B"),
    hrc_vars = NULL,
    weight_var = "W",
    resp_var = "R",
    max_contributors = 2
  ))
  expect_named(res, c("A", "B", "nb_obs", "R_tot", "R_sum_top2"))
  expect_equal(unclass(res$R_sum_top2), c(70, 100, 90, 90, NA, 70, 90, NA, 110))
})
