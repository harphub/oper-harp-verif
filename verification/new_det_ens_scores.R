# Defining some functions here to be used with "new_det/ens_scores" in
# harpPoint::det/ens_verify

# Prep and compute functions for % of obs with ensemble quantiles (quantile_coverage)
prep_ens_quantile_coverage <- function(.fcst, fcst_col, obs_col, opts, ...) {
  
  if (!is.null(opts$drop_members)) {
    stop("Include logic for opts$drop_members!", call. = FALSE)
  }
  
  if (is.null(opts$quant_l) || is.null(opts$quant_h)) {
    stop("Need to specify quant_l/h in new_ens_score_opts", call. = FALSE)
  } else {
    if (
      length(opts$quant_l) != 1 ||
      length(opts$quant_h) != 1 ||
      !is.finite(opts$quant_l) ||
      !is.finite(opts$quant_h) ||
      opts$quant_l < 0 ||
      opts$quant_h > 1 ||
      opts$quant_l >= opts$quant_h
    ) {
      stop("quant_l and quant_h must be valid, ordered probabilities between 0 and 1",
           call. = FALSE)
    }
    message(
      cli::col_br_yellow("Prepping data for quantile coverage with range ",
                         opts$quant_l," - ",opts$quant_h," "),
      appendLF = FALSE
    )
  }
  
  if (isTRUE(opts$debug)){
    message("\n")
    message("Debug info")
    print(.fcst)
    print(fcst_col)
    print(obs_col)
    print(opts)
    message("End of debug info\n")
  }
  
  .fcst <- .fcst %>%
    dplyr::mutate(
      quantile_lower = matrixStats::rowQuantiles(
        as.matrix(dplyr::pick(dplyr::all_of(fcst_col))),
        probs = opts$quant_l,
        na.rm = TRUE
      ),
      quantile_upper = matrixStats::rowQuantiles(
        as.matrix(dplyr::pick(dplyr::all_of(fcst_col))),
        probs = opts$quant_h,
        na.rm = TRUE
      ),
    )
  .fcst <- .fcst %>%
    dplyr::mutate(
      quantile_coverage = 
        .data[[obs_col]] >= quantile_lower &
        .data[[obs_col]] <= quantile_upper
    )
  
  message(cli::col_green(cli::symbol[["tick"]]))
  .fcst
}
compute_ens_quantile_coverage <- function(grouped_fcst, show_prog, pb_env, opts, ...) {
  dplyr::summarise(
    grouped_fcst,
    quantile_coverage = 100*mean(.data[["quantile_coverage"]],na.rm = TRUE)
  )
}
