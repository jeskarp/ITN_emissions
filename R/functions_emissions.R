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

#' Read the `materials` sheet. A packing_ratio of "estimated" is replaced by
#' that material's ratio to polyester from material_ratios() (PPPH pairs).
read_materials <- function(path = INPUTS) {
  m <- read_excel(path, sheet = "materials", col_types = "text")
  est <- tolower(m$packing_ratio) == "estimated"
  if (any(est)) {
    r <- material_ratios(path, read_parameters(path))$ratio
    m$packing_ratio[est] <- r[m$material[est]]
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
container_plan <- function(nets, cap20, cap40, par) {
  cap20 <- floor(cap20)
  cap40 <- floor(cap40)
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
#' bale_weight_kg: measured weight of a bale of individually bagged nets
#' (PPPH), or NA. Where given, it replaces net + bag + bale packaging; bulk
#' packing (no bags) removes the bags' weight. Where NA, the weight is built
#' up from net_weight_kg, individual_bag_kg and bale_packaging_kg.
cargo_weight <- function(nets, net_weight_kg, n_40ft, n_20ft, par,
                         packaging = "baled", bale_weight_kg = NA_real_) {
  bales     <- ceiling(nets / par$nets_per_bale)
  bag_kg    <- if (packaging == "bagged") par$individual_bag_kg else 0
  built_up  <- nets * (net_weight_kg + bag_kg) + bales * par$bale_packaging_kg
  measured  <- nets * (bale_weight_kg / par$nets_per_bale -
                         (par$individual_bag_kg - bag_kg))
  product_t <- ifelse(is.na(bale_weight_kg), built_up, measured) / 1000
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
## Container capacity
## ---------------------------------------------------------------------------
## Loads come from `container_capacity_data`, prioritising the factory data
## (capacity_source, PPPH): ITNs per 20 ft dry container (20DC) and per 40 ft
## high-cube (40HC), by Tsara product and size, standard packing (inner bag).

#' Ratio of each material's load to polyester's in the same container and
#' size: mean over same-source pairs (material_ratio_source), excluding rows
#' the source marks as estimates and non-standard (naked) packing.
material_ratios <- function(path = INPUTS, par) {
  d <- read_excel(path, "container_capacity_data") %>%
    filter(source_id == par$material_ratio_source, !estimate,
           is.na(inner_bag) | inner_bag)
  poly <- d %>% filter(material == "polyester") %>%
    select(size, container_type, polyester_nets = nets_per_container)
  pairs <- d %>% filter(material != "polyester") %>%
    inner_join(poly, by = c("size", "container_type")) %>%
    mutate(ratio = nets_per_container / polyester_nets)
  r <- pairs %>% group_by(material) %>% summarise(ratio = mean(ratio), n = n(), .groups = "drop")
  list(ratio = c(setNames(r$ratio, r$material), polyester = 1, reference = 1),
       pairs = pairs)
}

#' How many nets fit per container without individual bags, relative to
#' bagged: parameter bulk_packing_capacity_factor (1 = same load, per PPPH).
#' "estimated" uses the mean naked / bagged ratio over same-product,
#' same-size, same-container pairs in the data.
bulk_packing_factor <- function(path = INPUTS, par) {
  if (!identical(tolower(as.character(par$bulk_packing_capacity_factor)), "estimated"))
    return(as.numeric(par$bulk_packing_capacity_factor))
  d <- read_excel(path, "container_capacity_data") %>%
    filter(source_id == par$capacity_source, !is.na(inner_bag))
  pr <- inner_join(d %>% filter(!inner_bag), d %>% filter(inner_bag),
                   by = c("product", "size", "container_type"), suffix = c("_naked", "_bagged"))
  if (!nrow(pr)) return(1)
  mean(pr$nets_per_container_naked / pr$nets_per_container_bagged)
}

#' ITNs per 20 ft DC (cap20) and per 40 ft HC (cap40) for each row of `sc`
#' (needs product, size, material, packing_ratio).
#' 1. The source reports this product and size: use it directly.
#' 2. Otherwise: polyester (Tsara Soft) load at this size x the material ratio.
#'    Sizes the source does not report (e.g. the historical net) use
#'    capacity_reference_size.
container_capacities <- function(sc, par, path = INPUTS, packaging = "baled") {
  all <- read_excel(path, "container_capacity_data") %>%
    filter(source_id == par$capacity_source)
  d <- all %>%
    filter(container_type %in% c("20DC", "40HC"), is.na(inner_bag) | inner_bag) %>%
    select(product, material, size, container_type, nets_per_container)
  bale <- all %>% filter(is.na(inner_bag) | inner_bag, !is.na(bale_weight_kg)) %>%
    distinct(product, size, bale_weight_kg)
  # The factory loads are for individually bagged nets; bulk packing fits more.
  pack_f <- if (packaging == "baled") bulk_packing_factor(path, par) else 1
  wide <- function(x) x %>%
    tidyr::pivot_wider(names_from = container_type, values_from = nets_per_container)
  direct <- d %>% select(-material) %>% wide() %>%
    rename(direct20 = `20DC`, direct40 = `40HC`)
  base <- d %>% filter(material == "polyester") %>% select(-product, -material) %>% wide() %>%
    rename(base20 = `20DC`, base40 = `40HC`)
  if (!par$capacity_reference_size %in% base$size)
    stop("capacity_reference_size has no polyester load in ", par$capacity_source)
  sc %>%
    mutate(capacity_size = ifelse(size %in% base$size, size, par$capacity_reference_size)) %>%
    left_join(base, by = c("capacity_size" = "size")) %>%
    left_join(direct, by = c("product", "size")) %>%
    left_join(bale, by = c("product", "size")) %>%
    mutate(cap20 = coalesce(direct20, base20 * packing_ratio) * pack_f,
           cap40 = coalesce(direct40, base40 * packing_ratio) * pack_f,
           capacity_basis = ifelse(!is.na(direct40), paste(par$capacity_source, "direct"),
                                   paste0(par$capacity_source, " polyester at ", capacity_size,
                                          " x ", material, " ratio"))) %>%
    select(-base20, -base40, -direct20, -direct40)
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
  sc <- container_capacities(sc, par, packaging = packaging)

  plan <- container_plan(sc$nets_ordered, sc$cap20, sc$cap40, par)
  wt   <- cargo_weight(sc$nets_ordered, sc$net_weight_kg, plan$n_40ft, plan$n_20ft, par,
                       packaging, sc$bale_weight_kg)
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
