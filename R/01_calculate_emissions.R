## Step 1: calculate delivery emissions for every route x product.
## Reads data/inputs.xlsx and writes:
##   outputs/emissions_by_route.csv      every route x product, 50-net bales
##   outputs/emissions_historical.csv    historical net, both packaging eras
##   outputs/emissions_by_class.csv      per-net summary by class, era, method
##   outputs/emissions_by_year_class.csv AMP counts x per-net summary, both methods
## Run from the repository root.

source("R/functions_emissions.R")
dir.create("outputs", showWarnings = FALSE)

inp <- read_inputs()
par <- inp$par
methods <- c("conservative", "less_conservative")

## Current standard (50-net bales, no individual bags): all products.
results <- delivery_emissions(inp$routes, inp$products, inp$materials, par)
write.csv(results, "outputs/emissions_by_route.csv", row.names = FALSE)

## Historical net in both packaging eras (Figure 1).
hist_products <- filter(inp$products, product == par$historical_product)
historical_all <- bind_rows(lapply(c("bagged", "baled"), function(pk)
  delivery_emissions(inp$routes, hist_products, inp$materials, par, packaging = pk)))
write.csv(historical_all, "outputs/emissions_historical.csv", row.names = FALSE)

by_class <- bind_rows(lapply(c("bagged", "baled"), function(pk)
  bind_rows(lapply(methods, function(m)
    summarise_by_class(filter(historical_all, packaging == pk), par, m) %>%
      mutate(packaging = pk)))))
write.csv(by_class, "outputs/emissions_by_class.csv", row.names = FALSE)

## Each year uses the packaging of its era.
decade <- amp_long(inp$amp) %>%
  mutate(packaging = ifelse(year < par$bale_standard_year, "bagged", "baled")) %>%
  left_join(by_class, by = c("itn_class", "packaging"), relationship = "many-to-many") %>%
  mutate(low_kt = nets * low_kg_per_net / 1e6,
         mid_kt = nets * mid_kg_per_net / 1e6,
         high_kt = nets * high_kg_per_net / 1e6)
write.csv(decade, "outputs/emissions_by_year_class.csv", row.names = FALSE)

for (m in methods) {
  h <- filter(historical_all, packaging == par$historical_routes_packaging)[[method_column(m)]]
  d <- filter(decade, method == m)
  message(sprintf("[%s] historical transport per ITN: %.2f - %.2f kg CO2e (mean %.3f)",
                  m, min(h), max(h), mean(h)))
  message(sprintf("[%s] decade total: %.1f kt CO2e (%.1f - %.1f)",
                  m, sum(d$mid_kt), sum(d$low_kt), sum(d$high_kt)))
}
