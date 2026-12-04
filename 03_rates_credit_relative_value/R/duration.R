dv01_per_dollar <- function(duration) duration*1e-4

dv01_neutral_pair <- function(long_symbol, short_symbol, durations, gross=1) {
  dl <- durations[[long_symbol]]; ds <- durations[[short_symbol]]
  # dollar notionals with equal and opposite DV01 and requested gross absolute exposure
  wl <- gross*ds/(dl+ds); ws <- -gross*dl/(dl+ds)
  setNames(c(wl,ws),c(long_symbol,short_symbol))
}
