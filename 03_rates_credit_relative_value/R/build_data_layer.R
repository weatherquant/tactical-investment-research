source("03_rates_credit_relative_value/config.R")
source("03_rates_credit_relative_value/R/data.R")
source("03_rates_credit_relative_value/R/investability.R")
source("03_rates_credit_relative_value/R/curve_features.R")
source("03_rates_credit_relative_value/R/duration.R")
source("03_rates_credit_relative_value/R/credit_features.R")

build_paper3_data_layer <- function(config=rates_credit_config) {
  d <- build_rates_credit_data(config)
  d$treasury_features <- make_curve_features(d$treasury)
  d$credit_features <- make_credit_features(d$credit)
  d$investability <- make_investability_report(d,config)
  d
}
