## Supplementary table: assumptions and estimates behind the emissions
## estimates (Figures 1, 2 and S1). Values are read live from data/inputs.xlsx,
## so the table always matches the analysis. Writes
## outputs/tableS_assumptions.csv and outputs/tableS_assumptions.xlsx.

source("R/functions_emissions.R")
inp <- read_inputs()
p   <- inp$par
cap <- estimate_container_capacity(INPUTS, p)
mat <- setNames(inp$materials$packing_ratio, inp$materials$material)
hp  <- read_excel(INPUTS, "historical_products")
fmt <- function(x, d = 4) trimws(format(signif(x, d), big.mark = ",", scientific = FALSE, drop0trailing = TRUE))
P   <- function(name) paste0("parameters: ", name)

rows <- list(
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
    "None (bags add weight only)", "Estimate; no data available", "Not a parameter"),

  ## ---- Containers --------------------------------------------------------
  c("Containers", "Container types used",
    "40 ft high-cube containers, with a 20 ft container for the remainder if it fits (otherwise a part-filled 40 ft)",
    "Estimate", "Code: container_plan()"),
  c("Containers", "Polyester ITNs per 40 ft high-cube container (180 x 160 x 150 cm nets)",
    sprintf("%s nets", fmt(cap$capacity_40ft, 6)),
    "Mean across sources (UNHCR, Red Cross, WBMSC), each converted to a 40 ft high-cube and the reference net size",
    "container_capacity_data; parameters: estimate_container_capacity"),
  c("Containers", "Polyester ITNs per 20 ft container (180 x 160 x 150 cm nets)",
    sprintf("%s nets", fmt(cap$capacity_20ft, 6)),
    sprintf("40 ft high-cube estimate / %s (UNHCR ratio of 40 ft high-cube to 20 ft loads)", fmt(cap$container_ratios[["20DC"]])),
    "container_capacity_data; parameters: container_ratio_source"),
  c("Containers", "Polyethylene ITNs per polyester ITN in the same container space",
    fmt(mat[["polyethylene"]], 3),
    "Mean of same-source pairs: UNHCR 0.58, 0.59, 0.61; WBMSC 0.46",
    "materials: packing_ratio (polyethylene); container_capacity_data"),
  c("Containers", "Hybrid ITNs per polyester ITN in the same container space",
    fmt(mat[["hybrid"]], 3), "Estimate (assumed equal to polyethylene)",
    "materials: packing_ratio (hybrid)"),
  c("Containers", "Effect of ITN size on ITNs per container",
    sprintf("Inversely proportional to netting area (four walls plus roof), relative to %s cm", p$capacity_reference_size),
    "Red Cross catalogue: three rectangular net sizes in a 20 ft container fit within 1.5%",
    "parameters: use_size_capacity_scaling, capacity_reference_size"),
  c("Containers", "Material of the historical ITNs",
    paste(sprintf("%s: %s", sub("^ITN-[^:]*: ", "", hp$original_product), hp$material), collapse = "; "),
    "Author review of product specifications", "historical_products: material"),
  c("Containers", "Empty (tare) weight of a 20 ft container",
    sprintf("%s-%s t", fmt(p$container_20ft_tare_min_t), fmt(p$container_20ft_tare_max_t)),
    "Estimate", "parameters: container_20ft_tare_min_t, container_20ft_tare_max_t"),
  c("Containers", "Empty (tare) weight of a 40 ft high-cube container",
    sprintf("%s-%s t", fmt(p$container_40ft_tare_min_t), fmt(p$container_40ft_tare_max_t)),
    "Estimate", "parameters: container_40ft_tare_min_t, container_40ft_tare_max_t"),
  c("Containers", "TEU per container", sprintf("20 ft = %s; 40 ft = %s", p$teu_per_20ft, p$teu_per_40ft),
    "Standard definition", "parameters: teu_per_20ft, teu_per_40ft"),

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
    "Clean Cargo Working Group 2014, Asia-Africa trade lane; x 0.7 adjustment carried over from the original analysis",
    "parameters: ef_sea_ccwg_g_per_teu_km, ccwg_adjustment"),

  ## ---- Road --------------------------------------------------------------
  c("Road transport", "Trucks per container", "1 truck per container (20 ft or 40 ft)",
    "Estimate", "Code: container_plan()"),
  c("Road transport", "Truck fuel economy (less conservative, fuel-distance method)",
    sprintf("%s km per litre", fmt(p$road_fuel_economy_km_per_l)),
    "GHG Protocol Transport Tool inputs", P("road_fuel_economy_km_per_l")),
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
    "Author decision: report the higher estimate in the main text", P("main_transport_method")),
  c("Summaries", "Central estimate and bounds per ITN class",
    sprintf("Mean across routes; bounds = %s and %s percentiles across routes",
            paste0(100 * p$summary_quantile_low, "th"), paste0(100 * p$summary_quantile_high, "th")),
    "Author decision", "parameters: summary_quantile_low, summary_quantile_high"),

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
