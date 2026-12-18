## Supplementary table: assumptions and estimates behind the emissions
## estimates (Figures 1, 2 and S1). Values are read live from data/inputs.xlsx,
## so the table always matches the analysis. Writes
## outputs/tableS_assumptions.csv and outputs/tableS_assumptions.xlsx.

source("R/functions_emissions.R")
inp <- read_inputs()
p   <- inp$par
rat <- material_ratios(INPUTS, p)
cc  <- read_excel(INPUTS, "container_capacity_data") %>% filter(source_id == p$capacity_source)
ref <- cc %>% filter(material == "polyester", size == p$capacity_reference_size, is.na(inner_bag) | inner_bag)
mat <- setNames(inp$materials$packing_ratio, inp$materials$material)
hp  <- read_excel(INPUTS, "historical_products")
fmt <- function(x, d = 4) trimws(format(signif(x, d), big.mark = ",", scientific = FALSE, drop0trailing = TRUE))
P   <- function(name) paste0("parameters: ", name)

rows <- list(
  ## ---- Journeys ----------------------------------------------------------
  c("Journeys", "Factory-to-destination journeys (Figure 1A distances)",
    sprintf("%s journeys, including in-country production with no travel (Rwanda to Rwanda)", nrow(inp$journeys)),
    "Supplementary data 2, sheet A3; 4 DRC rows recorded as flights are excluded",
    "journeys"),
  c("Journeys", "Mode of transport",
    "Sea and road only; no ITNs are flown",
    "Author decision", "journeys"),
  c("Journeys", "Nautical miles to km", sprintf("x %s", fmt(p$nm_to_km)), "Standard conversion", P("nm_to_km")),

  ## ---- Order sizes -------------------------------------------------------
  c("Order size", "Number of ITNs per order (routes with a reported count)",
    "Reported number of ITNs", "PMI durability monitoring reports",
    "routes: nets_ordered (nets_basis = reported)"),
  c("Order size", "Number of ITNs per order (routes reporting population only)",
    sprintf("Population / %s x %s", fmt(p$people_per_net), fmt(p$net_order_surplus)),
    "Standard ITN quantification: 1 ITN per 1.8 people plus a 7% surplus, as oversupply is preferred",
    "routes: population; parameters: people_per_net, net_order_surplus"),

  ## ---- Nets and packaging ------------------------------------------------
  c("Nets and packaging", "Weight of one historical ITN",
    sprintf("%s kg", fmt(inp$products$net_weight_kg[inp$products$product == p$historical_product])),
    "Estimate", "products: net_weight_kg (Generic historical net)"),
  c("Nets and packaging", "Weight of one Tsara ITN, by product and size",
    sprintf("%s-%s kg", fmt(min(inp$products$net_weight_kg[-1])), fmt(max(inp$products$net_weight_kg[-1]))),
    "Supplementary data 1 (size tables; Boost uses the Soft table as no Boost table exists)",
    "products: net_weight_kg"),
  c("Nets and packaging", "ITNs per bale", sprintf("%s nets", fmt(p$nets_per_bale)),
    "Estimate (bale size held constant throughout)", P("nets_per_bale")),
  c("Nets and packaging", "Bale packaging weight", sprintf("%s kg per bale", fmt(p$bale_packaging_kg)),
    "Supplementary data 1, bale packaging (HDPE 0.18 + LDPE 0.15 + LDPE_PIR 0.22 kg)", P("bale_packaging_kg")),
  c("Nets and packaging", "Individual bag weight (nets individually bagged)",
    sprintf("%s kg per ITN", fmt(p$individual_bag_kg)),
    "Supplementary data 1, individual bags (LDPE)", P("individual_bag_kg")),
  c("Nets and packaging", "Year bulk packing replaced individual bags",
    sprintf("%s (earlier years: bales of individually bagged ITNs)", p$bale_standard_year),
    "UNICEF Supply Division: shift from individual bags to bulk packing as default standard in 2022",
    P("bale_standard_year")),
  c("Nets and packaging", "Packaging on the historical routes (Figures 1A-B, S1)",
    "Individually bagged", "Durability-monitoring campaigns predate the 2022 change to bulk packing",
    P("historical_routes_packaging")),
  c("Nets and packaging", "Container space taken by individual bags",
    if (bulk_packing_factor(INPUTS, p) == 1) "None: the same number of ITNs fit per container with or without individual bags; bags add weight only"
    else sprintf("Bulk-packed (unbagged) ITNs fit %s times as many per container as bagged ITNs", fmt(bulk_packing_factor(INPUTS, p), 3)),
    "PPPH (personal communication): removing bags does not reduce bale size, and naked nets are stacked more carefully",
    "parameters: bulk_packing_capacity_factor"),
  c("Nets and packaging", "Shipped weight of a bale of 50 Tsara ITNs",
    sprintf("%s-%s kg (bagged); minus 50 x %s kg of bags for bulk packing",
            fmt(min(cc$bale_weight_kg, na.rm = TRUE)), fmt(max(cc$bale_weight_kg, na.rm = TRUE)), fmt(p$individual_bag_kg)),
    "PPPH factory data, by product and size; where no bale weight is reported: 50 x ITN weight + bale packaging (+ bags)",
    "container_capacity_data: bale_weight_kg"),

  ## ---- Containers --------------------------------------------------------
  c("Containers", "Container types used",
    "40 ft high-cube containers, with a 20 ft container for the remainder if it fits (otherwise a part-filled 40 ft)",
    "Estimate", "Code: container_plan()"),
  c("Containers", "Tsara ITNs per 20 ft dry container and per 40 ft high-cube container, by product and size",
    sprintf("Factory loads, e.g. Tsara Soft 180 x 160 x 150 cm: %s (20 ft) and %s (40 ft high-cube)",
            fmt(ref$nets_per_container[ref$container_type == "20DC"], 6),
            fmt(ref$nets_per_container[ref$container_type == "40HC"], 6)),
    "PPPH factory data (standard packing with inner bag); product and size combinations without factory data use the Tsara Soft load at that size x the material ratio",
    "container_capacity_data (source_id = PPPH); parameters: capacity_source"),
  c("Containers", "Historical ITNs per container",
    sprintf("Tsara Soft load at %s cm x the material ratio", p$capacity_reference_size),
    "Estimate (historical net sizes unknown)", "parameters: capacity_reference_size"),
  c("Containers", "Polyethylene ITNs per polyester ITN in the same container space",
    fmt(rat$ratio[["polyethylene"]], 3),
    "PPPH factory data: mean Tsara Boost / Tsara Soft ratio, 190 x 180 x 150 cm, in 20 ft, 40 ft and 40 ft high-cube containers (0.56, 0.63, 0.65)",
    "materials: packing_ratio (polyethylene); parameters: material_ratio_source"),
  c("Containers", "Hybrid ITNs per polyester ITN in the same container space",
    fmt(rat$ratio[["hybrid"]], 3),
    "PPPH factory data: mean Tsara Plus / Tsara Soft ratio over 6 pairs (two sizes, three container types)",
    "materials: packing_ratio (hybrid); parameters: material_ratio_source"),
  c("Containers", "Material of the historical ITNs",
    paste(sprintf("%s: %s", sub("^ITN-[^:]*: ", "", hp$original_product), hp$material), collapse = "; "),
    "Product specifications", "historical_products: material"),
  c("Containers", "Empty (tare) weight of a 20 ft container",
    sprintf("%s-%s t", fmt(p$container_20ft_tare_min_t), fmt(p$container_20ft_tare_max_t)),
    "Estimate", "parameters: container_20ft_tare_min_t, container_20ft_tare_max_t"),
  c("Containers", "Empty (tare) weight of a 40 ft high-cube container",
    sprintf("%s-%s t", fmt(p$container_40ft_tare_min_t), fmt(p$container_40ft_tare_max_t)),
    "Estimate", "parameters: container_40ft_tare_min_t, container_40ft_tare_max_t"),
  c("Containers", "TEU per container", sprintf("20 ft = %s; 40 ft = %s", p$teu_per_20ft, p$teu_per_40ft),
    "Standard definition; sea emission factors are per TEU-km, so a 40 ft container counts as two 20 ft containers",
    "parameters: teu_per_20ft, teu_per_40ft"),

  ## ---- Sea ---------------------------------------------------------------
  c("Sea transport", "Sea distance uplift for deviation from the planned route",
    sprintf("x %s", fmt(p$sea_route_deviation_factor)), "Freightos method (Smart Freight Centre)",
    P("sea_route_deviation_factor")),
  c("Sea transport", "Emission factor, conservative method (Freightos / Clean Cargo)",
    sprintf("%s g CO2e per TEU-km", fmt(p$ef_sea_freightos_g_per_teu_km)),
    "Smart Freight Centre 2025: Clean Cargo well-to-wake, dry container, Asia-Africa trade lane",
    P("ef_sea_freightos_g_per_teu_km")),
  c("Sea transport", "Emission factor for intra-Africa legs (Zanzibar route B, Madagascar route A)",
    sprintf("%s g CO2e per TEU-km", fmt(p$ef_sea_freightos_intra_africa_g_per_teu_km)),
    "Smart Freight Centre 2025: Clean Cargo intra-Africa trade lane",
    "parameters: ef_sea_freightos_intra_africa_g_per_teu_km, use_intra_africa_factor; routes: intra_africa_sea"),
  c("Sea transport", "Emission factor, less conservative method (CCWG)",
    sprintf("%s g CO2e per TEU-km x %s", fmt(p$ef_sea_ccwg_g_per_teu_km), fmt(p$ccwg_adjustment)),
    "Clean Cargo Working Group 2014, Asia-Africa trade lane (no intra-Africa factor, so used for all sea legs). The published factor does not include the 70% vessel utilisation assumed for the Clean Cargo factors, so it is multiplied by 0.7",
    "parameters: ef_sea_ccwg_g_per_teu_km, ccwg_adjustment"),

  ## ---- Road --------------------------------------------------------------
  c("Road transport", "Trucks per container", "1 truck per container (20 ft or 40 ft)",
    "Estimate (originally analysis used one truck per TEU, i.e. two per 40 ft container)", "Code: container_plan()"),
  c("Road transport", "Truck fuel economy (less conservative, fuel-distance method)",
    sprintf("%s km per litre", fmt(p$road_fuel_economy_km_per_l)),
    "GHG Protocol Transport Tool v2.7, US average fuel economy for single-unit trucks with 2 axles and 6 or more tyres (7.7 mpg)",
    P("road_fuel_economy_km_per_l")),
  c("Road transport", "Diesel emission factor",
    sprintf("%s kg CO2 per litre", fmt(p$diesel_co2_kg_per_l)),
    "GHG Protocol Transport Tool v2.7 (on-road diesel)", P("diesel_co2_kg_per_l")),
  c("Road transport", "Weight-distance emission factors (conservative, tonne-km method)",
    sprintf("CO2 %s kg, CH4 %s g, N2O %s g per short ton-mile",
            fmt(p$road_tkm_co2_kg_per_short_ton_mile), fmt(p$road_tkm_ch4_g_per_short_ton_mile),
            fmt(p$road_tkm_n2o_g_per_short_ton_mile)),
    "GHG Protocol Transport Tool v2.7, medium-duty truck (US factors)",
    "parameters: road_tkm_co2/ch4/n2o_..._per_short_ton_mile"),
  c("Road transport", "Cargo weight used in the tonne-km method",
    "ITNs + packaging + upper tare weight", "Estimate (conservative)", "Code: cargo_weight()"),
  c("Road transport", "Global warming potentials",
    sprintf("CH4 %s; N2O %s", fmt(p$gwp_ch4), fmt(p$gwp_n2o)),
    "IPCC AR6 100-year values (as set in the GHG Protocol tool)", "parameters: gwp_ch4, gwp_n2o"),

  ## ---- Summaries ---------------------------------------------------------
  c("Summaries", "Method for main-text results",
    "Conservative: Freightos sea + tonne-km road (less conservative CCWG sea + fuel road in the supplement)",
    "Main results: report the higher estimate in the main text", P("main_transport_method")),
  c("Summaries", "Central estimate and bounds per ITN class",
    sprintf("Mean across routes; %s%% uncertainty interval = %s and %s percentiles across routes",
            100 * (p$summary_quantile_high - p$summary_quantile_low),
            paste0(100 * p$summary_quantile_low, "th"), paste0(100 * p$summary_quantile_high, "th")),
    "Chosen summary metric", "parameters: summary_quantile_low, summary_quantile_high"),
  c("Summaries", "Routes in the Figure S1B method comparison",
    if (is.numeric(p$figS1_max_shipping_km)) sprintf("Routes with sea distance up to %s km", fmt(p$figS1_max_shipping_km, 6))
    else "All routes (no distance cut-off)",
    "No truncating of results", P("figS1_max_shipping_km")),

  ## ---- Production ----------------------------------------------------------
  c("Production", "Production emissions per Tsara ITN (cradle to export port)",
    sprintf("%s-%s kg CO2e per ITN",
            fmt(min(rowSums(inp$products[-1, 5:7]))), fmt(max(rowSums(inp$products[-1, 5:7])))),
    "Supplementary data 1 (Table 1; excludes hooks and individual bags)",
    "products: production_scope1/2/3_kg_per_net")
)

tab <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
names(tab) <- c("Category", "Parameter", "Assumption", "Reference or reason",
                "Location in inputs spreadsheet")
dir.create("outputs", showWarnings = FALSE)
write.csv(tab, "outputs/tableS_assumptions.csv", row.names = FALSE)
writexl::write_xlsx(tab, "outputs/tableS_assumptions.xlsx")
message("Supplementary table: ", nrow(tab), " rows")
