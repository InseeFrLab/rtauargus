# write_hrc2 -----------------------------------------------------------------

context("write_hrc2")

# regression: issue #63 — write_hrc2() used to fail when the first column of
# the correspondence table had a single modality (a "Total" column at the top
# of the hierarchy):
#
#   Error in Ops.data.frame(corr_table, corr_table_dec_left) :
#     '==' only defined for equally-sized data frames
#
# The column is now ignored (dropped before the hierarchy is built), whatever
# the value of sort_table.

test_that("Total column in first position, sort_table = TRUE (#63)", {

  corr_table <- data.frame(
    level1 = c("Total", "Total", "Total"),
    level2 = c("A", "A", "B"),
    level3 = c("A1", "A2", "B1")
  )

  expect_no_error(
    res <- write_hrc2(
      corr_table = corr_table,
      file_name = tempfile(fileext = ".hrc"),
      sort_table = TRUE
    )
  )

  # the "Total" column is ignored; "B" having a single child, a fictional
  # root is added for it (adjust_unique_roots = TRUE by default)
  expect_equal(
    readLines(res),
    c("A", "@A1", "@A2", "B", "@B1", "@ZZZB1")
  )
})

test_that("Total column in first position, sort_table = FALSE (#63)", {

  corr_table <- data.frame(
    level1 = c("Total", "Total", "Total"),
    level2 = c("A", "A", "B"),
    level3 = c("A1", "A2", "B1")
  )

  expect_no_error(
    res <- write_hrc2(
      corr_table = corr_table,
      file_name = tempfile(fileext = ".hrc"),
      sort_table = FALSE,
      adjust_unique_roots = FALSE
    )
  )

  expect_equal(
    readLines(res),
    c("A", "@A1", "@A2", "B", "@B1")
  )
})

test_that("the single-modality column is ignored", {

  with_total <- data.frame(
    level1 = c("Total", "Total", "Total"),
    level2 = c("A", "A", "B"),
    level3 = c("A1", "A2", "B1")
  )

  without_total <- data.frame(
    level2 = c("A", "A", "B"),
    level3 = c("A1", "A2", "B1")
  )

  hrc_with_total <- write_hrc2(
    with_total, tempfile(fileext = ".hrc"),
    sort_table = TRUE, adjust_unique_roots = FALSE
  )

  hrc_without_total <- write_hrc2(
    without_total, tempfile(fileext = ".hrc"),
    sort_table = TRUE, adjust_unique_roots = FALSE
  )

  # the resulting .hrc is exactly the one from the table without the
  # "Total" column
  expect_equal(readLines(hrc_with_total), readLines(hrc_without_total))
  expect_equal(
    readLines(hrc_with_total),
    c("A", "@A1", "@A2", "B", "@B1")
  )
})

test_that("sorting still applies after the column is dropped", {

  corr_table <- data.frame(
    level1 = c("Total", "Total"),
    level2 = c("B", "A"),
    level3 = c("B1", "A1")
  )

  hrc_sorted <- write_hrc2(
    corr_table, tempfile(fileext = ".hrc"),
    sort_table = TRUE, adjust_unique_roots = FALSE
  )

  hrc_unsorted <- write_hrc2(
    corr_table, tempfile(fileext = ".hrc"),
    sort_table = FALSE, adjust_unique_roots = FALSE
  )

  expect_equal(readLines(hrc_sorted), c("A", "@A1", "B", "@B1"))
  expect_equal(readLines(hrc_unsorted), c("B", "@B1", "A", "@A1"))
})

test_that("two columns, one being \"Total\": single-level hierarchy", {

  corr_table <- data.frame(
    level1 = rep("Total", 3),
    level2 = c("C", "A", "B")
  )

  res <- write_hrc2(
    corr_table, tempfile(fileext = ".hrc"),
    sort_table = TRUE
  )

  expect_equal(readLines(res), c("A", "B", "C"))
})

test_that("only the first column is affected", {

  corr_table <- data.frame(
    level1 = c("A", "A", "B"),
    level2 = rep("Total", 3),
    level3 = c("A1", "A2", "B1")
  )

  res <- write_hrc2(
    corr_table, tempfile(fileext = ".hrc"),
    sort_table = TRUE, adjust_unique_roots = FALSE
  )

  expect_equal(
    readLines(res),
    c("A", "@Total", "@@A1", "@@A2", "B", "@@B1")
  )
})

test_that("single-row table (#63)", {

  corr_table <- data.frame(
    level1 = "Total",
    level2 = "A",
    level3 = "A1"
  )

  expect_no_error(
    res <- write_hrc2(corr_table, tempfile(fileext = ".hrc"))
  )

  expect_equal(readLines(res), c("A", "@ZZZA1", "@A1"))
})

test_that("regression: table without a single-modality column", {

  astral <- data.frame(
    type    = c("planet", "planet", "star", "star", "star", "other", "other"),
    details = c("telluric", "gasgiant", "bluestar", "whitedwarf",
                "reddwarf", "blackhole", "pulsar")
  )

  res <- write_hrc2(astral, tempfile(fileext = ".hrc"), sort_table = TRUE)

  expect_equal(
    readLines(res),
    c("other", "@blackhole", "@pulsar",
      "planet", "@gasgiant", "@telluric",
      "star", "@bluestar", "@reddwarf", "@whitedwarf")
  )
})