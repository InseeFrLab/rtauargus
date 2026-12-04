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

test_that("tabulate_micro_data without hrc (c A, resp c R R2) returns 3 multi-response rows", {
  res <- rtauargus::tabulate_micro_data(
    df = mk_df(),
    cat_vars = "A",
    hrc_vars = NULL,
    pond_var = "W",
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
    pond_var = "W",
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
    pond_var = "W",
    resp_var = "R"
  )
  expect_s3_class(res, "data.table")
  expect_named(res, c("ACTIVITY1", "ACTIVITY2", "SIZE", "nb_obs", "R_tot", "R_max"))
  expect_equal(nrow(res), 26L)
  expect_true("ACTIVITY1" %in% names(res))
  expect_true("ACTIVITY2" %in% names(res))
  expect_false("ACTIVITY" %in% names(res))
})
