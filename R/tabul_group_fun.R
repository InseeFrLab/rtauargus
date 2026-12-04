################################################################################
# Le programme ci-dessous propose une fonction pour construire un tableau
# croisant plusieurs variables catégorielles avec l'ensemble des marges
# nécessaire. Ce code devra être adapté aux cas d'usages réels
################################################################################

# Returns the n largest values of x (descending), padded with NA when x has
# fewer than n non-NA values. Used to compute the first n largest contributors
# of a cell for NK(n, k) dominance primary secrets (see tabulate_micro_data).
topn_max_vals <- function(x, n){
  x <- x[!is.na(x)]
  if(length(x) == 0) return(rep(NA_real_, n))
  ord <- order(x, decreasing = TRUE)
  out <- c(x[ord], rep(NA_real_, max(0L, n - length(x))))[seq_len(n)]
  unname(out)
}

tabul_group_dt <- function(
    df,
    group_var = NULL,
    pond_var = NULL,
    exten_var,
    resp_var,
    max_contributors = 1L,
    marge_label = "Ensemble"
){

  if(!is.numeric(max_contributors) || length(max_contributors) != 1 ||
     max_contributors != floor(max_contributors) || max_contributors < 1){
    stop("`max_contributors` must be a positive integer")
  }
  n <- as.integer(max_contributors)

  ponderation = nb_obs = nb_obs.tot = NULL # due to NSE notes in R CMD check

  data_dt <- as.data.table(df)
  data_dt$ponderation <- if(is.null(pond_var)) 1 else data_dt[[pond_var]]
  data_dt$nb_obs <- 1

  # Only compute `max` when n = 1 (it is the kept contributor column then);
  # for n > 1 the contributor column is <R>_sum_topn, computed below, and the
  # per-group `max` would be discarded by the final column selection.
  summary_spec <- function(x, ponderation) {
    out <- list(tot = sum(x*ponderation, na.rm=TRUE))
    if(n == 1L) out$max <- max(x, na.rm=TRUE)
    out
  }

  res <- data_dt[
    ,
    as.list(unlist(lapply(.SD, function(x) summary_spec(x, ponderation)))),
    by = group_var,
    .SDcols = c(resp_var, "nb_obs")
  ]
  # nb_obs.max exists only when n = 1 (see summary_spec); drop the temp columns.
  res[,nb_obs := nb_obs.tot][,`:=`(nb_obs.tot = NULL)]
  if(n == 1L) res[,`:=`(nb_obs.max = NULL)]

  # Sum of the n largest contributors of the response variables, computed
  # group-wise outside of j (data.table does not expand nested vectors in j).
  # For n = 1 this equals the historical `max` column and is not computed here.
  if(n > 1 && !is.null(resp_var)) {
    for(r in resp_var) {
      if(is.null(group_var)) {
        vals <- cumsum(topn_max_vals(data_dt[[r]], n))[n]
      } else {
        vals <- vapply(
          split(data_dt, by = group_var, drop = TRUE),
          function(g) cumsum(topn_max_vals(g[[r]], n))[n],
          numeric(1)
        )
      }
      data.table::set(res, j = paste0(r, ".sum_top", n), value = vals)
    }
  }

  names(res) <- sapply(names(res), function(x) gsub("[.]","_",x))

  var_marges <- base::setdiff(exten_var, group_var)
  for(var_cat in var_marges){
    res[[var_cat]] <- marge_label
  }

  # Contributor columns: <R>_max (largest contributor) when n = 1, otherwise
  # only <R>_sum_topn (sum of the n largest contributors).
  contrib_cols <- if(is.null(resp_var)) character(0) else
    if(n == 1L) paste0(resp_var, "_max") else paste0(resp_var, "_sum_top", n)

  if(is.null(resp_var)){
    res <- res[, .SD, .SDcols = c(exten_var, "nb_obs")]
  }else{
    res <- res[, .SD, .SDcols = c(exten_var, "nb_obs", paste0(resp_var,"_tot"), contrib_cols)]
  }

  return(res)
}

all_croisements <- function(vec){
  l <- do.call("c", lapply(seq_along(vec), function(i) combn(vec, i, FUN = list)))
  l[[length(l)+1]] <- ""
  return(l)
}

tabul_group_all_margins <- function(
    df,
    cat_var = NULL,
    pond_var = NULL,
    resp_var = NULL,
    max_contributors = 1L,
    marge_label = "Total"
){

  croisements <- all_croisements(cat_var)

  res <- rbindlist(
    lapply(
      croisements,
      function(groups){
        tabul_group_dt(
          df = df,
          group_var = if(groups[1] == "") NULL else groups,
          pond_var = pond_var,
          exten_var = cat_var,
          resp_var = resp_var,
          max_contributors = max_contributors,
          marge_label = marge_label
        )
      }),
    use.names=TRUE
  )

  # Contributor columns: <R>_max (largest contributor) when n = 1, otherwise
  # only <R>_sum_topn (sum of the n largest contributors).
  contrib_cols <- if(is.null(resp_var)) character(0) else
    if(max_contributors == 1L) paste0(resp_var, "_max") else paste0(resp_var, "_sum_top", max_contributors)

  if(is.null(resp_var)){
    res[, .SD, .SDcols = c(cat_var, "nb_obs")]
  }else{
    res[, .SD, .SDcols = c(cat_var, "nb_obs", paste0(resp_var,"_tot"), contrib_cols)]
  }

  return(res)
}

#' tabulate grouped data with all margins, handling hierarchical variables
#'
#' @param df data.frame or data.table
#' @param cat_vars vector of categorical variables but not hierarchical
#' @param hrc_vars named list (name = VAR final name, value = VAR current names)
#' @param pond_var weight (NULL if no weight is used).
#'   \lifecycle{deprecated} Use `weight_var` instead. / Poids (NULL si aucun poids n'est utilisé).
#'   Utiliser `weight_var` à la place.
#' @param weight_var weight (NULL if no weight is used).
#'   \lifecycle{superseded}
#' @param resp_var vector of response variables (NULL to only compute frequency table)
#' @param max_contributors positive integer n. Number of largest contributors
#'   per cell to keep, to compute the primary secret based on the NK(n, k)
#'   dominance rule (n = number of largest contributors considered, k = the
#'   threshold in percent): a cell is secret if the sum of its n largest
#'   contributions (of the response variable) exceeds k% of the cell total.
#'   For every response variable, exactly one contributor column is produced:
#'   with the default `max_contributors = 1` it is `<R>_max`, the largest
#'   contributor (backwards compatible); with `max_contributors = n > 1` it is
#'   `<R>_sum_topn`, the sum of the n largest values of R in the cell, and no
#'   other contributor column is kept (neither `<R>_max` nor any
#'   `<R>_sum_topi` with i < n). The (n, k) dominance rule then reads, e.g.
#'   for (2, 85): `TURNOVER_sum_top2 / TURNOVER_tot > 0.85` (with the usual
#'   `TURNOVER_tot == 0` guard, as in `summarize_secret`). If a cell has less
#'   than n non-NA observations, `<R>_sum_topn` is `NA`. Only response
#'   variables are considered: the frequency is governed by the FREQ rule on
#'   `nb_obs`.
#' @param marge_label label of margins (applied to all cat and hrc variables)
#'
#' @return a tibble
#' @export
#'
#' @examples
#' library(data.table)
#'
#' data("indiv_dt")
#'
#' #Non hierarchical variables
#' res_all_dtp <- tabulate_micro_data(
#'   df = indiv_dt,
#'   #categorical but not hierarchical variables
#'   cat_vars = c("A10", "SIZE","CJ"),
#'   #weight var
#'   weight_var = "WEIGHT",
#'   #response variable
#'   resp_var = "TURNOVER",
#'   # Labels of the margins
#'   marge_label = "Total"
#' )
#' str(res_all_dtp)
#'
#' #With one hierarchical variable
#' res_all_dtph <- tabulate_micro_data(
#'   df = indiv_dt,
#'   #categorical but not hierarchical variables
#'   cat_vars = c("SIZE","CJ"),
#'   #categorical nested variables
#'   hrc_vars = list(ACTIVITY = c("A10","A21")),
#'   weight_var = "WEIGHT",
#'   resp_var = c("TURNOVER","PRODUCTION"),
#'   marge_label = "Total"
#' )
#' str(res_all_dtph)
#'
#' # With the 2 largest contributors per cell, to apply the (2, 85) dominance
#' # rule as TURNOVER_sum_top2 / TURNOVER_tot > 0.85
#' res_all_dtp2 <- tabulate_micro_data(
#'   df = indiv_dt,
#'   cat_vars = c("SIZE","CJ"),
#'   weight_var = "WEIGHT",
#'   resp_var = "TURNOVER",
#'   max_contributors = 2,
#'   marge_label = "Total"
#' )
#' str(res_all_dtp2)
#'
#' @rawNamespace import(data.table, except = transpose)
tabulate_micro_data <- function(
    df,
    cat_vars = NULL,
    hrc_vars = NULL,
    pond_var = NULL,
    weight_var = NULL,
    resp_var = NULL,
    max_contributors = 1L,
    marge_label = "Total"
){
  if(!is.numeric(max_contributors) || length(max_contributors) != 1 ||
     max_contributors != floor(max_contributors) || max_contributors < 1){
    stop("`max_contributors` must be a positive integer")
  }

  if (!is.null(pond_var)) {
    lifecycle::deprecate_soft(
      when = "1.3.7",
      what = "tabulate_micro_data(pond_var)",
      with = "tabulate_micro_data(weight_var)",
      details = "La variable pond_var est dépréciée, utilisez weight_var à la place. / pond_var is deprecated; please use weight_var instead."
    )
    if (!is.null(weight_var)) {
      stop(
        "`pond_var` and `weight_var` are both specified. ",
        "Please use `weight_var` only. / Les arguments pond_var et weight_var ",
        "ne doivent pas être utilisés ensemble. Veuillez n'utiliser que weight_var."
      )
    }
  }
  weight_var <- rlang::`%||%`(weight_var, pond_var)

  setDT(df)

  if(is.null(hrc_vars)){
    result <- tabul_group_all_margins(
      df = df,
      cat_var = cat_vars,
      pond_var = weight_var,
      resp_var,
      max_contributors,
      marge_label
    )
  }else{

    hrc_vars_l <- do.call(
      "expand.grid",
      args = list(hrc_vars, stringsAsFactors = FALSE)
    ) %>%
      as.list() %>%
      purrr::transpose() %>%
      purrr::map(unlist)

    result_l <- purrr::map(
      hrc_vars_l,
      function(hrc){
        res <- tabul_group_all_margins(
          df = df,
          cat_var = unname(c(hrc, cat_vars)),
          pond_var = weight_var,
          resp_var,
          max_contributors,
          marge_label
        )
        names(res)[names(res) %in% hrc] <- names(hrc)
        return(res[,.SD, .SDcols = ])
      }
    )
    result <- rbindlist(result_l, use.names = TRUE)
  }

  return(unique(result))
}

