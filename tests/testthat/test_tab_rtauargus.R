# inform_opt_suppress_once -----------------------------------------------

# Le message recommandant OPT(1,1000) pour les tableaux de volumes doit
# etre affiche une seule fois par session, lors du premier appel de
# tab_rtauargus() (cf. issue #76, fichier modifications.txt).

local_reset_opt_message <- function(env = parent.frame()) {
  state <- rtauargus:::rtauargus_state
  old <- state$opt_suppress_msg_shown
  withr::defer(state$opt_suppress_msg_shown <- old, envir = env)
  state$opt_suppress_msg_shown <- NULL
  invisible(state)
}

test_that("the OPT(1,1000) recommendation is displayed on first call", {

  local_reset_opt_message()

  msg <- testthat::capture_messages(rtauargus:::inform_opt_suppress_once())

  expect_length(msg, 1L)
  expect_match(msg, "OPT\\(1,1000\\)")
  expect_match(msg, "volume tables")
  expect_match(msg, "MOD\\(1,5,1,0,0\\)")
  # l'etat de session est marque comme message deja affiche
  expect_true(isTRUE(rtauargus:::rtauargus_state$opt_suppress_msg_shown))

})

test_that("the message is not displayed again during the same session", {

  local_reset_opt_message()

  testthat::capture_messages(rtauargus:::inform_opt_suppress_once())

  expect_no_message(rtauargus:::inform_opt_suppress_once())
  expect_no_message(rtauargus:::inform_opt_suppress_once())

})
