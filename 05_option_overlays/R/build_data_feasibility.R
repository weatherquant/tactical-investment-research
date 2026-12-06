source("05_option_overlays/config.R")
source("05_option_overlays/R/io_helpers.R")
source("05_option_overlays/R/cboe_benchmarks.R")
source("05_option_overlays/R/equity_benchmark.R")
source("05_option_overlays/R/feasibility_audit.R")

build_option_overlay_feasibility <- function(config=option_overlay_config,refresh=FALSE) {
  invisible(lapply(config$paths,dir.create,recursive=TRUE,showWarnings=FALSE))
  cboe <- fetch_all_cboe_overlay_indices(config,refresh)
  equity <- fetch_equity_benchmark(config)
  coverage <- write_option_data_feasibility(cboe,equity,config)
  list(cboe=cboe$data,cboe_audit=cboe$audit,equity=equity,coverage=coverage)
}
