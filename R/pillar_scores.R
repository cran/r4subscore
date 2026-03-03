#' Compute Pillar Scores
#'
#' Aggregates indicator scores into pillar-level scores (one per domain).
#' Each pillar score is the mean of its indicator scores.
#'
#' @param evidence A validated evidence data.frame.
#' @param config An `sci_config` from [sci_config_default()].
#'
#' @return A tibble with columns: `pillar`, `pillar_score`, `n_indicators`,
#'   `weight`.
#'
#' @examples
#' \donttest{
#' ctx <- r4subcore::r4sub_run_context(study_id = "STUDY01")
#' ev <- r4subcore::as_evidence(
#'   data.frame(
#'     asset_type = "dataset", asset_id = "ADSL",
#'     source_name = "test", source_version = "1.0",
#'     indicator_id = "Q-001", indicator_name = "Test",
#'     indicator_domain = "quality", severity = "high",
#'     result = "fail", metric_value = 1, metric_unit = "n",
#'     message = "Example finding", location = "ADSL",
#'     evidence_payload = "{}", stringsAsFactors = FALSE
#'   ), ctx = ctx
#' )
#' ps <- compute_pillar_scores(ev)
#' ps
#' }
#'
#' @export
compute_pillar_scores <- function(evidence, config = sci_config_default()) {
  ind_scores <- compute_indicator_scores(evidence)

  all_pillars <- names(config$pillar_weights)

  rows <- lapply(all_pillars, function(p) {
    sub <- ind_scores[ind_scores$indicator_domain == p, , drop = FALSE]
    if (nrow(sub) == 0L) {
      score <- NA_real_
      n_ind <- 0L
    } else {
      valid <- sub$indicator_score[!is.na(sub$indicator_score)]
      score <- if (length(valid) == 0L) NA_real_ else mean(valid)
      n_ind <- nrow(sub)
    }

    tibble::tibble(
      pillar       = p,
      pillar_score = score,
      n_indicators = as.integer(n_ind),
      weight       = unname(config$pillar_weights[p])
    )
  })

  dplyr::bind_rows(rows)
}
