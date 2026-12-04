# User-facing warning when a modular (MOD) run was truncated by its
# per-subtable max time limit. The binding reports the number of
# time-limited solves (hitas_time_limited_solves); e_suppress_mod must
# surface a warning when that count is positive and stay silent when
# it is zero. A real end-to-end time limit is not reproducible in the
# suite, so the binding is shadowed in the namespace (the MOD run
# itself is real, on the microdata fixture).

fx <- test_path("fixtures", "engine")

micro_batch <- function(extra = NULL) {
  c(
    sprintf('<OPENMICRODATA> "%s"', file.path(fx, "ex.asc")),
    sprintf('<OPENMETADATA> "%s"', file.path(fx, "ex.rda")),
    '<SPECIFYTABLE> "Size""Reg"|"Amt"||',
    "<SAFETYRULE> NK(2,50)|NK(0,0)",
    "<READMICRODATA>",
    extra,
    "<GOINTERACTIVE>"
  )
}

# Run a MOD batch on the fixture through the internal batch runner
# (run_arb name is taken by the exported upstream function).
run_mod_batch <- function(lines) {
  arb <- tempfile(fileext = ".arb")
  on.exit(unlink(arb), add = TRUE)
  writeLines(lines, arb)
  suppressMessages(rtauargus.native:::run_engine_batch(arb))
}

# Run `expr` with the time-limit counter binding shadowed in the
# rtauargus.native namespace (the binding wrapper is defined there in
# the staged package; engine_run.R resolves free variables through the
# namespace environment). The original binding is restored on exit.
with_time_limited_solves <- function(count, expr) {
  ns <- asNamespace("rtauargus.native")
  fun_name <- "hitas_time_limited_solves"
  orig <- get(fun_name, envir = ns)
  unlockBinding(fun_name, ns)
  assign(fun_name, function(self) as.integer(count), envir = ns)
  on.exit({
    unlockBinding(fun_name, ns)
    assign(fun_name, orig, envir = ns)
    lockBinding(fun_name, ns)
  }, add = TRUE)
  expr
}

test_that("MOD emits a warning when the run hit its max time limit", {
  with_time_limited_solves(3L, {
    expect_warning(
      run_mod_batch(micro_batch("<SUPPRESS> MOD(1)")),
      "max time limit in 3 subtable"
    )
  })
})

test_that("MOD stays silent when no solve was time-limited", {
  with_time_limited_solves(0L, {
    expect_no_warning(
      run_mod_batch(micro_batch("<SUPPRESS> MOD(1)"))
    )
  })
})
