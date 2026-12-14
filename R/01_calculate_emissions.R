## Step 1: calculate delivery emissions for every route x product.
## Reads data/inputs.xlsx, writes outputs/emissions_by_route.csv and
## outputs/emissions_by_class.csv. Run from the repository root.

source("R/functions_emissions.R")
dir.create("outputs", showWarnings = FALSE)

inp <- read_inputs()
par <- inp$par

results <- delivery_emissions(inp$routes, inp$products, inp$materials, par)
write.csv(results, "outputs/emissions_by_route.csv", row.names = FALSE)

## Historical analysis (Figure 1): original PMI routes and net classes.
historical <- filter(results, product == par$historical_product)
by_class <- summarise_by_class(historical, par)
write.csv(by_class, "outputs/emissions_by_class.csv", row.names = FALSE)

decade <- amp_long(inp$amp) %>%
  left_join(by_class, by = "itn_class") %>%
  mutate(low_kt = nets * low_kg_per_net / 1e6,
         mid_kt = nets * mid_kg_per_net / 1e6,
         high_kt = nets * high_kg_per_net / 1e6)
write.csv(decade, "outputs/emissions_by_year_class.csv", row.names = FALSE)

message("Historical transport emissions per ITN: ",
        sprintf("%.2f - %.2f kg CO2e", min(historical$transport_min_kg_per_net),
                max(historical$transport_max_kg_per_net)))
print(decade %>% group_by(itn_class) %>%
        summarise(nets = sum(nets), mid_kt = sum(mid_kt), low_kt = sum(low_kt),
                  high_kt = sum(high_kt)))
message(sprintf("Decade total: %.1f kt CO2e (%.0f - %.0f)",
                sum(decade$mid_kt), sum(decade$low_kt), sum(decade$high_kt)))
