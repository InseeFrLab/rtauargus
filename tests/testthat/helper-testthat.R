# Test helper — rtauargus
#
# The test of R/tabul_group_fun.R accesses the internal functions via
# rtauargus:::xxx. The `:::` operator requires a *namespace* named `rtauargus`:
# a plain `source()` in the global environment is not enough.
#
# In CI (devtools::test / R CMD check), the rtauargus package is installed and
# its namespace is loaded: the helper below short-circuits everything
# (isNamespaceLoaded is TRUE) and never shadows the real package.
#
# Locally, in an LS3 pod where the package is NOT installed, we fall back on
# pkgload::load_all, which loads the rtauargus namespace straight from the
# source directory without installing anything and without writing anything
# outside the repository's file system. load_all does not check the
# availability of the package's Imports (unlike R CMD INSTALL), so it can
# load the package even when some Imports are missing from the pod.
#
# The helper builds no package, installs nothing, and does not modify
# .libPaths nor the working directory: it merely loads the namespace.

if (!isNamespaceLoaded("rtauargus")) {
  # Root of the package (where DESCRIPTION lives). The helper lives in
  # <pkgroot>/tests/testthat/ ; we try the current working directory then two
  # levels up, to cover launches from the root as well as from
  # tests/testthat.
  .pkg_root <- function() {
    candidates <- c(
      ".",
      file.path(".."),
      file.path("..", "..")
    )
    for (p in candidates) {
      if (file.exists(file.path(p, "DESCRIPTION"))) return(normalizePath(p, mustWork = FALSE))
    }
    stop(
      "helper-testthat.R: cannot locate the package root ",
      "(DESCRIPTION) from the working directory ", getwd(),
      call. = FALSE
    )
  }

  if (!requireNamespace("pkgload", quietly = TRUE)) {
    stop(
      "helper-testthat.R: the rtauargus namespace is not loaded and ",
      "pkgload is unavailable: cannot load the package for the tests.",
      call. = FALSE
    )
  }

  # quiet = TRUE + helpers = FALSE: do not source the helpers again
  # (we are already in them) and do not emit any loading trace.
  suppressMessages(pkgload::load_all(.pkg_root(), quiet = TRUE, helpers = FALSE))
}
