# =============================================================================
# DATA VALIDATION, PROVENANCE AND HYBRID ASSEMBLY
# =============================================================================

required_curve_columns <- function() {
  c("Date", "Symbol", "Contract", "MonthsAhead", "Settlement", "Source")
}

validate_curve_panel <- function(data, universe, config, stop_on_error = TRUE) {
  errors <- character(); warnings <- character()
  missing <- setdiff(required_curve_columns(), names(data))
  if (length(missing)) errors <- c(errors, paste("Missing columns:", paste(missing, collapse = ", ")))
  if (!length(missing)) {
    if (anyNA(data$Date)) errors <- c(errors, "Date contains missing values.")
    if (any(!is.finite(data$Settlement) | data$Settlement <= 0)) {
      errors <- c(errors, "Settlement contains non-positive or non-finite values.")
    }
    key <- paste(data$Date, data$Symbol, data$Contract)
    if (anyDuplicated(key)) errors <- c(errors, "Duplicate Date-Symbol-Contract rows detected.")
    unknown <- setdiff(unique(data$Symbol), universe$symbol)
    if (length(unknown)) warnings <- c(warnings, paste("Unknown symbols:", paste(unknown, collapse = ", ")))
    invalid_source <- setdiff(unique(data$Source), c("empirical_nasdaq_datalink", "synthetic_calibrated"))
    if (length(invalid_source)) errors <- c(errors, paste("Invalid source labels:", paste(invalid_source, collapse = ", ")))
  }
  result <- list(valid = !length(errors), errors = errors, warnings = warnings)
  if (stop_on_error && length(errors)) stop(paste(errors, collapse = "\n"))
  result
}

curve_coverage_report <- function(data, universe, config) {
  grid <- expand.grid(Symbol = universe$symbol, Contract = config$contracts,
                      stringsAsFactors = FALSE)
  rows <- lapply(seq_len(nrow(grid)), function(i) {
    x <- data[data$Symbol == grid$Symbol[i] & data$Contract == grid$Contract[i], ]
    data.frame(
      Symbol = grid$Symbol[i], Contract = grid$Contract[i],
      Source = if (nrow(x)) paste(sort(unique(x$Source)), collapse = "+") else NA_character_,
      Observations = nrow(x), FirstDate = if (nrow(x)) min(x$Date) else as.Date(NA),
      LastDate = if (nrow(x)) max(x$Date) else as.Date(NA),
      SufficientHistory = nrow(x) >= config$minimum_history_days,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

symbols_with_complete_empirical_curve <- function(empirical_data, config) {
  if (is.null(empirical_data) || !nrow(empirical_data)) return(character())
  required <- sort(config$contracts)
  symbols <- unique(empirical_data$Symbol)
  symbols[vapply(symbols, function(s) {
    x <- empirical_data[empirical_data$Symbol == s, ]
    counts <- table(x$Contract)
    all(as.character(required) %in% names(counts)) &&
      all(counts[as.character(required)] >= config$minimum_history_days)
  }, logical(1))]
}

assemble_hybrid_panel <- function(empirical_data, synthetic_data, universe, config) {
  empirical_symbols <- symbols_with_complete_empirical_curve(empirical_data, config)
  if (config$data_mode == "empirical") {
    if (!length(empirical_symbols)) stop("No symbols have complete empirical curves.")
    out <- empirical_data[empirical_data$Symbol %in% empirical_symbols, ]
  } else if (config$data_mode == "synthetic") {
    out <- synthetic_data
  } else {
    missing_symbols <- setdiff(universe$symbol, empirical_symbols)
    empirical_piece <- if (length(empirical_symbols)) {
      empirical_data[empirical_data$Symbol %in% empirical_symbols, ]
    } else NULL
    synthetic_piece <- synthetic_data[synthetic_data$Symbol %in% missing_symbols, ]
    out <- rbind(empirical_piece, synthetic_piece)
  }
  out <- out[order(out$Date, out$Symbol, out$Contract), ]
  rownames(out) <- NULL
  validate_curve_panel(out, universe, config)
  out
}

write_data_manifest <- function(panel, empirical_report, config) {
  dir.create(config$paths$tables, recursive = TRUE, showWarnings = FALSE)
  manifest <- aggregate(
    Settlement ~ Symbol + Contract + Source,
    data = panel,
    FUN = length
  )
  names(manifest)[names(manifest) == "Settlement"] <- "Observations"
  utils::write.csv(manifest, file.path(config$paths$tables, "data_manifest.csv"), row.names = FALSE)
  if (!is.null(empirical_report)) {
    utils::write.csv(empirical_report,
                     file.path(config$paths$tables, "empirical_download_report.csv"),
                     row.names = FALSE)
  }
  invisible(manifest)
}
