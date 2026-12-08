#' Check replicate validity per VDI 4630
#'
#' Computes pairwise deviations between all replicate measurement positions
#' of the same sample (`probe`) in the same trough (`wanne`), for the final
#' biogas yield and the final methane content. VDI 4630 requires that the
#' deviation between replicates does not exceed defined thresholds
#' (typically < 5–20 % depending on the homogeneity of the substrate).
#'
#' All pairwise combinations are generated with [utils::combn()], so the
#' function works for 2 or more replicates. Groups with only one position
#' have no pair and are dropped from the result.
#'
#' @param yields A tibble as returned in `$yields` by [calc_yields()], with
#'   one row per measurement position and columns `projekt`, `probe`,
#'   `wanne`, `messplatz`, `biogas_yield_fm` and `methane_perc`.
#'
#' @return A tibble with one row per pair of replicates per `projekt`,
#'   `probe` and `wanne`, with columns:
#' \describe{
#'   \item{`pruefglied`}{The pair of `messplatz` IDs, e.g. `"w1-2-w1-3"`.}
#'   \item{`biogas_mean`, `ch4_mean`}{Mean final biogas yield (mL/g FM)
#'     and mean methane content (%) of the pair.}
#'   \item{`biogas_diff`, `ch4_diff`}{Absolute difference within the pair.}
#'   \item{`biogas_dev_pct`, `ch4_dev_pct`}{Difference relative to the pair
#'     mean, in %.}
#' }
#'
#' @references
#' VDI 4630 (2016), Section 5.3.4.
#'
#' @seealso [calc_yields()], [run_batch_pipeline()]
#'
#' @examples
#' \dontrun{
#' df_yields <- calc_yields(daily, term$condition)
#' validity  <- check_validity(df_yields$yields)
#'
#' # pairs above 10 % deviation
#' dplyr::filter(validity, biogas_dev_pct > 10)
#' }
#'
#' @export
check_validity <- function(yields) {

  yields |>
    dplyr::group_by(projekt, probe, wanne) |>
    dplyr::reframe(
      pruefglied  = list(
        if (dplyr::n() > 1)
          utils::combn(messplatz, 2, paste0, collapse = "-")
        else messplatz
      ),
      biogas_mean = list(
        if (dplyr::n() > 1) utils::combn(biogas_yield_fm, 2, mean)
        else biogas_yield_fm
      ),
      biogas_diff = list(
        if (dplyr::n() > 1) abs(utils::combn(biogas_yield_fm, 2, diff))
        else NA_real_
      ),
      ch4_mean    = list(
        if (dplyr::n() > 1) utils::combn(methane_perc, 2, mean)
        else methane_perc
      ),
      ch4_diff    = list(
        if (dplyr::n() > 1) abs(utils::combn(methane_perc, 2, diff))
        else NA_real_
      )
    ) |>
    tidyr::drop_na() |>
    tidyr::unnest(cols = c(pruefglied, biogas_mean, biogas_diff, ch4_mean, ch4_diff)) |>
    dplyr::mutate(
      biogas_dev_pct = biogas_diff / biogas_mean * 100,
      ch4_dev_pct    = ch4_diff    / ch4_mean    * 100
    )
}
