# =============================================================================
# BUILD COMPLETE PAPER 2 DATA LAYER
# Run from the tactical-investment-research repository root.
# =============================================================================

source("02_commodity_curve_momentum/config.R")
source("02_commodity_curve_momentum/R/universe.R")
source("02_commodity_curve_momentum/R/futures_data.R")
source("02_commodity_curve_momentum/R/synthetic_curves.R")
source("02_commodity_curve_momentum/R/data_validation.R")

build_commodity_data_layer <- function(config = commodity_config, verbose = TRUE) {
  validate_commodity_config(config)
  universe <- commodity_universe()
  validate_commodity_universe(universe)
  invisible(lapply(config$paths, dir.create, recursive = TRUE, showWarnings = FALSE))

  synthetic <- simulate_synthetic_curves(universe, config)
  empirical <- list(data = NULL, report = NULL, api_key_present = FALSE)

  if (config$data_mode %in% c("empirical", "hybrid")) {
    empirical <- download_empirical_curves(universe, config, verbose = verbose)
  }

  panel <- assemble_hybrid_panel(
    empirical_data = empirical$data,
    synthetic_data = synthetic,
    universe = universe,
    config = config
  )

  coverage <- curve_coverage_report(panel, universe, config)
  provenance <- aggregate(
    Settlement ~ Symbol + Source,
    data = panel,
    FUN = length
  )
  names(provenance)[3] <- "Observations"

  saveRDS(panel, file.path(config$paths$processed, "commodity_curve_panel.rds"))
  saveRDS(synthetic, file.path(config$paths$synthetic, "synthetic_curve_panel.rds"))
  utils::write.csv(coverage, file.path(config$paths$tables, "curve_coverage.csv"), row.names = FALSE)
  utils::write.csv(provenance, file.path(config$paths$tables, "data_provenance.csv"), row.names = FALSE)
  write_data_manifest(panel, empirical$report, config)

  if (verbose) {
    message("Data mode: ", config$data_mode)
    message("Panel rows: ", nrow(panel))
    message("Empirical symbols with complete curves: ",
            paste(symbols_with_complete_empirical_curve(empirical$data, config), collapse = ", "))
    message("Processed panel: ", file.path(config$paths$processed, "commodity_curve_panel.rds"))
  }

  list(
    config = config,
    universe = universe,
    panel = panel,
    coverage = coverage,
    provenance = provenance,
    empirical_report = empirical$report,
    api_key_present = empirical$api_key_present
  )
}

# Deliberately do not run automatically when sourced.
# commodity_data <- build_commodity_data_layer()
