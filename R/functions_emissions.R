## Functions for the ITN delivery emissions pipeline.
## All numbers come from data/inputs.xlsx; nothing is hard-coded here.

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
})

INPUTS <- "data/inputs.xlsx"

## ---------------------------------------------------------------------------
## Input loading
## ---------------------------------------------------------------------------

#' Read the `parameters` sheet into a named list. Numeric-looking values are
#' converted to numbers, TRUE/FALSE to logicals, everything else stays text.
read_parameters <- function(path = INPUTS) {
  p <- read_excel(path, sheet = "parameters", col_types = "text")
  vals <- lapply(p$value, function(v) {
    if (toupper(v) %in% c("TRUE", "FALSE")) return(as.logical(toupper(v)))
    num <- suppressWarnings(as.numeric(v))
    if (!is.na(num)) num else v
  })
  setNames(vals, p$name)
}

read_inputs <- function(path = INPUTS) {
  list(
    par       = read_parameters(path),
    materials = read_excel(path, sheet = "materials"),
    products  = read_excel(path, sheet = "products"),
    routes    = read_excel(path, sheet = "routes"),
    journeys  = read_excel(path, sheet = "journeys"),
    amp       = read_excel(path, sheet = "amp_counts")
  )
}

## ---------------------------------------------------------------------------
## Cargo: containers and weights
## ---------------------------------------------------------------------------

#' Container plan for an order, following the manuscript Methods: full 40-ft
#' containers, then one last container for the remainder: 20-ft if it fits,
#' otherwise a part-filled 40-ft. Capacities scale with the material's packing
#' ratio (nets of that material per reference net volume).
container_plan <- function(nets, packing_ratio, par) {
  cap20 <- floor(par$container_20ft_capacity_nets * packing_ratio)
  cap40 <- floor(par$container_40ft_capacity_nets * packing_ratio)
  n40_full  <- floor(nets / cap40)
  remainder <- nets - n40_full * cap40
  last_20ft <- remainder > 0 & remainder <= cap20
  last_40ft <- remainder > cap20
  tibble(
    n_40ft     = n40_full + last_40ft,
    n_20ft     = as.integer(last_20ft),
    n_trucks   = n40_full + last_20ft + last_40ft,
    teu        = (n40_full + last_40ft) * par$teu_per_40ft + last_20ft * par$teu_per_20ft
  )
}

#' Cargo weight in tonnes: nets, bale packaging and (optional) individual bags,
#' plus empty-container (tare) weight as a min/max range.
cargo_weight <- function(nets, net_weight_kg, n_40ft, n_20ft, par) {
  bales     <- ceiling(nets / par$nets_per_bale)
  product_t <- (nets * (net_weight_kg + par$individual_bag_kg) +
                bales * par$bale_packaging_kg) / 1000
  tibble(
    product_weight_t   = product_t,
    total_weight_min_t = product_t + n_40ft * par$container_40ft_tare_min_t +
                                     n_20ft * par$container_20ft_tare_min_t,
    total_weight_max_t = product_t + n_40ft * par$container_40ft_tare_max_t +
                                     n_20ft * par$container_20ft_tare_max_t
  )
}

## ---------------------------------------------------------------------------
## Sea
## ---------------------------------------------------------------------------

#' Sea emissions (t CO2e) = EF (g/TEU-km) x TEU x distance (km) / 1e6, with the
#' distance converted from nautical miles and uplifted for route deviation.
#' `use_intra_africa` switches the Freightos factor for legs flagged as
#' intra-Africa (default from the parameters sheet).
sea_emissions <- function(sea_nm, teu, intra_africa_sea, par,
                          use_intra_africa = par$use_intra_africa_factor) {
  km <- sea_nm * par$nm_to_km * par$sea_route_deviation_factor
  ef_freightos <- ifelse(use_intra_africa & intra_africa_sea,
                         par$ef_sea_freightos_intra_africa_g_per_teu_km,
                         par$ef_sea_freightos_g_per_teu_km)
  ef_ccwg <- par$ef_sea_ccwg_g_per_teu_km * par$ccwg_adjustment
  tibble(
    sea_km            = km,
    sea_freightos_t   = ef_freightos * teu * km / 1e6,
    sea_ccwg_t        = ef_ccwg * teu * km / 1e6
  )
}

## ---------------------------------------------------------------------------
## Road (reproduces the GHG Protocol Transport Tool v2.7)
## ---------------------------------------------------------------------------

#' Fuel-distance method: every truck drives the full land distance;
#' litres = vehicle-km / fuel economy; CO2 = litres x diesel factor.
road_fuel_emissions <- function(land_km, n_trucks, par) {
  vehicle_km <- land_km * n_trucks
  litres <- vehicle_km / par$road_fuel_economy_km_per_l
  tibble(road_vehicle_km = vehicle_km, road_fuel_l = litres,
         road_fuel_t = litres * par$diesel_co2_kg_per_l / 1000)
}

#' Weight-distance (tonne-km) method, Medium-Duty Truck: total cargo weight x
#' land distance, in short ton-miles, with CO2, CH4 and N2O converted with GWPs.
road_tkm_emissions <- function(land_km, weight_t, par) {
  stm <- weight_t * land_km / (par$tonnes_per_short_ton * par$km_per_mile)
  co2_kg <- stm * par$road_tkm_co2_kg_per_short_ton_mile
  ch4_kg <- stm * par$road_tkm_ch4_g_per_short_ton_mile / 1000
  n2o_kg <- stm * par$road_tkm_n2o_g_per_short_ton_mile / 1000
  tibble(road_tonne_km = weight_t * land_km,
         road_tkm_t = (co2_kg + ch4_kg * par$gwp_ch4 + n2o_kg * par$gwp_n2o) / 1000)
}

## ---------------------------------------------------------------------------
## Full scenario
## ---------------------------------------------------------------------------

#' Emissions for every route x product combination.
#' Bounds: min = CCWG sea + fuel road; max = Freightos sea + tonne-km road
#' (tonne-km uses the maximum total weight); mid = mean of min and max.
#' Production emissions (cradle-to-export port) are added where the product
#' has them.
delivery_emissions <- function(routes, products, materials, par,
                               use_intra_africa = par$use_intra_africa_factor) {
  products <- left_join(products, materials %>% select(material, packing_ratio),
                        by = "material")
  if (any(is.na(products$packing_ratio)))
    stop("Every product material needs a row in the `materials` sheet.")

  sc <- tidyr::crossing(routes, products %>% rename(product_source = source)) %>%
    mutate(land_km = land_km_leg1 + land_km_leg2)

  plan <- container_plan(sc$nets_ordered, sc$packing_ratio, par)
  wt   <- cargo_weight(sc$nets_ordered, sc$net_weight_kg, plan$n_40ft, plan$n_20ft, par)
  sea  <- sea_emissions(sc$sea_nm, plan$teu, sc$intra_africa_sea, par, use_intra_africa)
  fuel <- road_fuel_emissions(sc$land_km, plan$n_trucks, par)
  tkm  <- road_tkm_emissions(sc$land_km, wt$total_weight_max_t, par)

  bind_cols(sc, plan, wt, sea, fuel, tkm) %>%
    mutate(
      transport_min_t = sea_ccwg_t + road_fuel_t,
      transport_max_t = sea_freightos_t + road_tkm_t,
      transport_mid_t = (transport_min_t + transport_max_t) / 2,
      transport_min_kg_per_net = 1000 * transport_min_t / nets_ordered,
      transport_max_kg_per_net = 1000 * transport_max_t / nets_ordered,
      transport_mid_kg_per_net = 1000 * transport_mid_t / nets_ordered,
      production_kg_per_net = production_scope1_kg_per_net +
        production_scope2_kg_per_net + production_scope3_kg_per_net,
      production_t = production_kg_per_net * nets_ordered / 1000,
      total_min_t = production_t + transport_min_t,
      total_max_t = production_t + transport_max_t,
      total_mid_t = production_t + transport_mid_t,
      total_mid_kg_per_net = 1000 * total_mid_t / nets_ordered
    )
}

#' Per-ITN transport emissions summarised by ITN class (Figure 1C), following
#' the original analysis: low = quantile of per-route minima, mid = quantile of
#' midpoints, high = quantile of maxima.
summarise_by_class <- function(res, par) {
  res %>%
    group_by(itn_class) %>%
    summarise(
      n_routes = n(),
      low_kg_per_net  = quantile(transport_min_kg_per_net, par$summary_quantile_low,  na.rm = TRUE),
      mid_kg_per_net  = quantile(transport_mid_kg_per_net, par$summary_quantile_mid,  na.rm = TRUE),
      high_kg_per_net = quantile(transport_max_kg_per_net, par$summary_quantile_high, na.rm = TRUE),
      .groups = "drop")
}

#' Map ITN class names used in the routes sheet to the AMP count columns.
amp_long <- function(amp) {
  amp %>%
    pivot_longer(-year, names_to = "amp_class", values_to = "nets") %>%
    mutate(itn_class = recode(amp_class,
                              pyrethroid_only = "Pyrethroid only",
                              pyrethroid_pbo = "Pyrethroid-PBO",
                              pyrethroid_pyrrole = "Pyrethroid-Pyrrole"))
}
