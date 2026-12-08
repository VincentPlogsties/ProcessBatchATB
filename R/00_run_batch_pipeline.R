#' Run the full batch fermentation pipeline
#'
#' Convenience wrapper that calls all pipeline steps in sequence:
#' [import_samples()], [import_gaswerte()], [calc_gasvol()], [calc_daily()],
#' [calc_termination()], [calc_yields()] and [check_validity()], draws the
#' QC plots with [plot_qc()] and writes the results with
#' [LabExport::export_results()].
#'
#' @param protokoll_path Character scalar. Directory containing the protocol
#'   file (`Protokoll*.xlsx`) with the sample sheet and the gas measurement
#'   sheets. Default `"data"`.
#' @param projekt Character scalar or `NULL`. Prepended to the output file
#'   names (`YYYYMMDD_<projekt>_<file_stem>.*`). Default `NULL` (no prefix).
#' @param file_stem Character scalar. Base name of the output files, without
#'   date prefix or extension. Default `"batchtest_results"`.
#' @param bad_channels Character vector. Measurement positions (`messplatz`)
#'   to exclude, e.g. `c("w1-1", "w3-12")`. Default `character(0)`.
#' @param output_dir Character scalar. Directory for the output files,
#'   created if needed. Default `"results"`.
#' @param export_xlsx Logical. Also write an `.xlsx` with one sheet per
#'   results table? The `.rds` is always written. Default `FALSE`.
#'
#' @return Invisibly, a named list with elements:
#' \describe{
#'   \item{`yields_daily`}{Daily cumulative yields per position, from
#'     [calc_yields()].}
#'   \item{`yields`}{Final yields per position (last valid day), from
#'     [calc_yields()].}
#'   \item{`validity`}{Pairwise replicate deviations, from
#'     [check_validity()].}
#'   \item{`abbruch`}{Daily `vol_perc` per position in long format, from
#'     [calc_termination()].}
#'   \item{`abbruch_wide`}{The same in wide format (one column per
#'     position), from [calc_termination()].}
#' }
#'
#' @section Side effects:
#' Prints the QC plots from [plot_qc()] and writes
#' `YYYYMMDD_[<projekt>_]<file_stem>.rds` (and `.xlsx` if
#' `export_xlsx = TRUE`) to `output_dir`.
#'
#' @seealso [LabExport::export_results()], [LabExport::use_template()] for
#'   the report template `batch_results_template.qmd`.
#'
#' @examples
#' \dontrun{
#' results <- run_batch_pipeline(
#'   protokoll_path = "data",
#'   projekt        = "GT_2024_01",
#'   bad_channels   = c("w1-1", "w3-12"),
#'   export_xlsx    = TRUE
#' )
#'
#' results$yields
#' results$validity
#' }
#'
#' @export
run_batch_pipeline <- function(
    protokoll_path = "data",
    projekt        = NULL,
    bad_channels   = character(0),
    output_dir     = "results",
    file_stem      = "batchtest_results",
    export_xlsx    = FALSE
) {
  message("=== ProcessBatchATB Pipeline ===")

  message("[1/8] Importing sample protocol...")
  samples <- import_samples(protokoll_path)

  message("[2/8] Importing gas measurements...")
  gaswerte <- import_gaswerte(protokoll_path)

  message("[3/8] Calculating normalised gas volumes...")
  df_gas <- calc_gasvol(gaswerte, samples, bad_channels = bad_channels)

  message("[4/8] Aggregating daily summaries...")
  df_daily <- calc_daily(df_gas)

  message("[5/8] Evaluating VDI 4630 termination criterion...")
  termination_result <- calc_termination(df_daily)

  message("[6/8] Computing yields and validity check...")
  df_yields   <- calc_yields(df_daily, termination_result$condition)
  df_validity <- check_validity(df_yields$yields)

  message("[7/8] Plotting cumulative daily volumes...")
  plot_qc(df_daily, termination_result$abbruch)

  results <- list(
    yields_daily = df_yields$yields_daily,
    yields       = df_yields$yields,
    validity     = df_validity,
    abbruch      = termination_result$abbruch,
    abbruch_wide = termination_result$abbruch_wide
  )

  message("[8/8] Exporting results...")
  LabExport::export_results(
    results,
    projekt    = projekt,
    output_dir = output_dir,
    file_stem  = file_stem,
    write_xlsx = export_xlsx
  )

  invisible(results)
}

# devtools::document()   # regenerates man/ files from roxygen comments
# devtools::check()      # runs R CMD check: missing imports, broken docs, etc.
# devtools::test()       # runs the tests in tests/testthat/

