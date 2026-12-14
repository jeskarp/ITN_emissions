## Check: the R functions reproduce the legacy spreadsheet
## (data/Supplement data 2 Emissions_v2.xlsx, sheet "Collated Table 1 data")
## when given the spreadsheet's own intermediate values (containers, weights,
## distances). Differences in the main pipeline then come only from the
## changed assumptions, not from the formulas.

source("R/functions_emissions.R")
par <- read_parameters()

old <- read_excel("data/Supplement data 2 Emissions_v2.xlsx", "Collated Table 1 data",
                  .name_repair = "unique_quiet")[1:58, ]
num <- function(x) suppressWarnings(as.numeric(x))
teu      <- num(old[["Number of 20-ft containers for factory to arrival port"]])
nm       <- num(old[[12]])
land_km  <- num(old$land_distance)
w_max    <- num(old$TotalShippedWeight_mtMAX)

sea  <- sea_emissions(ifelse(is.na(nm), 0, nm), teu, FALSE, par)
fuel <- road_fuel_emissions(land_km, teu, par)        # spreadsheet: one truck per TEU
tkm  <- road_tkm_emissions(land_km, w_max, par)

compare <- tibble(
  check = c("Sea, Freightos (col AC)", "Sea, CCWG (col AD)",
            "Road, tonne-km (col AF)", "Road, fuel (col AG)"),
  max_abs_difference_t = c(
    max(abs(sea$sea_freightos_t - num(old$`Freightos_method mtCO2e`)), na.rm = TRUE),
    max(abs(sea$sea_ccwg_t      - num(old$CCWGmethod)), na.rm = TRUE),
    max(abs(tkm$road_tkm_t - num(old[[32]])), na.rm = TRUE),
    max(abs(fuel$road_fuel_t - num(old[[33]])), na.rm = TRUE)),
  rows_differing_over_0.5pct = c(
    sum(abs(sea$sea_freightos_t / num(old$`Freightos_method mtCO2e`) - 1) > 0.005, na.rm = TRUE),
    sum(abs(sea$sea_ccwg_t / num(old$CCWGmethod) - 1) > 0.005, na.rm = TRUE),
    sum(abs(tkm$road_tkm_t / num(old[[32]]) - 1) > 0.005, na.rm = TRUE),
    sum(abs(fuel$road_fuel_t / num(old[[33]]) - 1) > 0.005, na.rm = TRUE)))
print(compare)

bad <- which(abs(tkm$road_tkm_t / num(old[[32]]) - 1) > 0.005 |
             abs(fuel$road_fuel_t / num(old[[33]]) - 1) > 0.005)
if (length(bad)) {
  message("Rows where the pasted GHG Protocol results do not match the row's own inputs:")
  print(tibble(row = bad + 1, label = old$Country[bad], land_km = land_km[bad], teu = teu[bad],
               tkm_R = tkm$road_tkm_t[bad], tkm_sheet = num(old[[32]])[bad],
               fuel_R = fuel$road_fuel_t[bad], fuel_sheet = num(old[[33]])[bad]))
}
