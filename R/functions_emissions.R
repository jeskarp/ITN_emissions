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
  par <- setNames(vals, p$name)
  if (isTRUE(par$estimate_container_capacity)) {
    est <- estimate_container_capacity(path, par)
    par$container_20ft_capacity_nets <- est$capacity_20ft
    par$container_40ft_capacity_nets <- est$capacity_40ft
  }
  par
}

#' Read the `materials` sheet. A packing_ratio of "estimated" is replaced by
#' the mean polyethylene/polyester ratio from same-source, same-container
#' pairs in `container_capacity_data`.
read_materials <- function(path = INPUTS) {
  m <- read_excel(path, sheet = "materials", col_types = "text")
  est <- tolower(m$packing_ratio) == "estimated"
  if (any(est)) {
    pe <- estimate_container_capacity(path, read_parameters(path))$polyethylene_ratio
    m$packing_ratio[est] <- pe
  }
  m$packing_ratio_estimated <- est
  m$packing_ratio <- as.numeric(m$packing_ratio)
  m
}

#' Read the `routes` sheet. Where nets_basis is "population", the order is
#' population / people_per_net x net_order_surplus (standard quantification:
#' 1.8 people per net plus a 7% surplus). Other rows keep the reported count.
read_routes <- function(path = INPUTS, par = read_parameters(path)) {
  hp <- read_excel(path, sheet = "historical_products") %>%
    select(original_product, original_material = material)
  read_excel(path, sheet = "routes") %>%
    left_join(hp, by = "original_product") %>%
    mutate(nets_ordered = ifelse(
      nets_basis == "population",
      round(population / par$people_per_net * par$net_order_surplus),
      nets_ordered))
}

read_inputs <- function(path = INPUTS) {
  list(
    par       = read_parameters(path),
    materials = read_materials(path),
    products  = read_excel(path, sheet = "products"),
    routes    = read_routes(path),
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
cargo_weight <- function(nets, net_weight_kg, n_40ft, n_20ft, par,
                         packaging = "baled") {
  bales     <- ceiling(nets / par$nets_per_bale)
  bag_kg    <- if (packaging == "bagged") par$individual_bag_kg else 0
  product_t <- (nets * (net_weight_kg + bag_kg) +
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
## Net size and container capacity
## ---------------------------------------------------------------------------

#' Netting area (cm^2) of a rectangular net given as "L x W x H" (cm):
#' four walls plus the roof.
net_area_cm2 <- function(size) {
  d <- strsplit(gsub("\\s", "", size), "x")
  vapply(d, function(v) {
    v <- suppressWarnings(as.numeric(v))
    if (length(v) != 3 || anyNA(v)) return(NA_real_)
    2 * (v[1] + v[2]) * v[3] + v[1] * v[2]
  }, numeric(1))
}

#' Relative number of nets per container for a given size, against the
#' reference size the base capacities refer to. Nets per container is taken as
#' inversely proportional to netting area (Red Cross catalogue data in the
#' `container_capacity_by_size` sheet support this; see check_size_capacity()).
#' Sizes that cannot be parsed (e.g. the historical net) get factor 1.
size_packing_factor <- function(size, par) {
  if (!isTRUE(par$use_size_capacity_scaling)) return(rep(1, length(size)))
  f <- net_area_cm2(par$capacity_reference_size) / net_area_cm2(size)
  ifelse(is.na(f), 1, f)
}

#' How well the inverse-area rule fits the Red Cross data (one source, three
#' rectangular sizes, same container).
check_size_capacity <- function(path = INPUTS) {
  readxl::read_excel(path, "container_capacity_data") %>%
    filter(grepl("redcross", source), shape == "rectangular") %>%
    mutate(area_m2 = net_area_cm2(size) / 1e4,
           nets_x_area = nets_per_container * area_m2,
           predicted = round(mean(nets_x_area) / area_m2))
}

#' Estimate polyester nets per 20 ft DC and per 40 ft HC container, for the
#' reference net size, from the `container_capacity_data` sheet.
#' 1. Container conversion ratios (40HC/20DC, 40HC/40DC) come from the source
#'    that reports all three container types for polyester (UNHCR).
#' 2. Every polyester row flagged use_in_estimate is converted to a 40 ft HC
#'    equivalent, and to the reference size by netting area where a size is
#'    given.
#' 3. Rows are averaged within each source, then across sources (one vote
#'    per source), giving the 40 ft HC capacity; the 20 ft DC capacity is
#'    that divided by the 40HC/20DC ratio.
#' Also returns the polyethylene/polyester ratio from same-source pairs, for
#' comparison with the `materials` sheet (it is not applied automatically).
estimate_container_capacity <- function(path = INPUTS, par) {
  d <- readxl::read_excel(path, "container_capacity_data")
  poly <- d %>% filter(material == "polyester")
  ref <- poly %>% filter(source_id == par$container_ratio_source) %>%
    select(container_type, nets_per_container) %>%
    tibble::deframe()
  ratio <- c("40HC" = 1,
             "40DC" = unname(ref["40HC"] / ref["40DC"]),
             "20DC" = unname(ref["40HC"] / ref["20DC"]))
  size_f <- function(size) {
    f <- net_area_cm2(size) / net_area_cm2(par$capacity_reference_size)
    ifelse(is.na(f), 1, f)
  }
  rows <- poly %>%
    filter(use_in_estimate) %>%
    mutate(hc_equivalent = nets_per_container * ratio[container_type] *
             size_f(size))
  by_source <- rows %>% group_by(source_id) %>%
    summarise(hc_equivalent = mean(hc_equivalent), n_rows = n(), .groups = "drop")
  cap40 <- mean(by_source$hc_equivalent)
  pe <- d %>% filter(material == "polyethylene") %>%
    inner_join(poly %>% select(source_id, container_type, poly_nets = nets_per_container),
               by = c("source_id", "container_type")) %>%
    mutate(pe_ratio = nets_per_container / poly_nets)
  list(capacity_40ft = round(cap40),
       capacity_20ft = round(cap40 / ratio["20DC"]),
       container_ratios = ratio,
       rows = rows, by_source = by_source,
       polyethylene_pairs = pe,
       polyethylene_ratio = mean(pe$pe_ratio))
}

## ---------------------------------------------------------------------------
## Full scenario
## ---------------------------------------------------------------------------

#' Emissions for every route x product combination.
#' Bounds: min = CCWG sea + fuel road; max = Freightos sea + tonne-km road
#' (tonne-km uses the maximum total weight); mid = mean of min and max.
#' Production emissions (cradle-to-export port) are added where the product
#' has them.
#' packaging: "baled" (50-net bales, no individual bags; current standard) or
#' "bagged" (each net also in an individual bag). Bags add weight only;
#' container capacities are unchanged.
delivery_emissions <- function(routes, products, materials, par,
                               use_intra_africa = par$use_intra_africa_factor,
                               packaging = "baled") {
  # A product with material "original" (the historical net) takes the
  # material of each route's original product (original_material column).
  sc <- tidyr::crossing(routes, products %>% rename(product_source = source)) %>%
    mutate(land_km = land_km_leg1 + land_km_leg2,
           material = ifelse(material == "original", original_material, material)) %>%
    left_join(materials %>% select(material, packing_ratio), by = "material")
  if (any(is.na(sc$packing_ratio)))
    stop("Every material needs a row in the `materials` sheet (check original_material in routes).")
  # Bigger nets -> fewer per container. The size factor applies equally to
  # every material; the material ratio and size factor multiply.
  sc <- sc %>%
    mutate(size_factor = size_packing_factor(size, par),
           packing_ratio = packing_ratio * size_factor)

  plan <- container_plan(sc$nets_ordered, sc$packing_ratio, par)
  wt   <- cargo_weight(sc$nets_ordered, sc$net_weight_kg, plan$n_40ft, plan$n_20ft, par, packaging)
  sea  <- sea_emissions(sc$sea_nm, plan$teu, sc$intra_africa_sea, par, use_intra_africa)
  fuel <- road_fuel_emissions(sc$land_km, plan$n_trucks, par)
  tkm  <- road_tkm_emissions(sc$land_km, wt$total_weight_max_t, par)

  bind_cols(sc, plan, wt, sea, fuel, tkm) %>%
    mutate(packaging = packaging,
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
#' Per-net transport emissions column for a method.
#' conservative = Freightos sea + tonne-km road (systematically higher; main
#' text); less_conservative = CCWG sea + fuel-based road (supplement).
method_column <- function(method) {
  switch(method,
         conservative      = "transport_max_kg_per_net",
         less_conservative = "transport_min_kg_per_net",
         stop("Unknown method: ", method))
}

#' Summary by ITN class for one method: mean across routes, with bounds
#' from the spread across routes (quantiles set in the parameters sheet).
summarise_by_class <- function(res, par, method = par$main_transport_method) {
  col <- method_column(method)
  res %>%
    group_by(itn_class) %>%
    summarise(
      method = method,
      n_routes = n(),
      low_kg_per_net  = quantile(.data[[col]], par$summary_quantile_low,  na.rm = TRUE),
      mid_kg_per_net  = mean(.data[[col]], na.rm = TRUE),
      high_kg_per_net = quantile(.data[[col]], par$summary_quantile_high, na.rm = TRUE),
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
