## Figure S1: per-ITN transport emissions by estimation method (historical routes).
## A) range per route against total distance covered (road distance x trucks);
## B) method comparison for routes below the shipping-distance cut-off.
## Needs outputs from R/01_calculate_emissions.R.

source("R/functions_emissions.R")
suppressPackageStartupMessages({library(ggplot2); library(patchwork)})
par <- read_parameters()
dp <- read.csv("outputs/emissions_historical.csv") %>%
  filter(packaging == par$historical_routes_packaging) %>%
  mutate(Road_fuel = 1000 * road_fuel_t / nets_ordered,
         Road_weight = 1000 * road_tkm_t / nets_ordered,
         ship_freightos = 1000 * sea_freightos_t / nets_ordered,
         ship_CCWG = 1000 * sea_ccwg_t / nets_ordered)

line_dat <- bind_rows(
  transmute(dp, distance = road_vehicle_km, lower = pmin(Road_fuel, Road_weight),
            upper = pmax(Road_fuel, Road_weight), mode = "Road"),
  transmute(dp, distance = sea_km, lower = pmin(ship_freightos, ship_CCWG),
            upper = pmax(ship_freightos, ship_CCWG), mode = "Ship"))
## figS1_max_shipping_km = "none" (or blank) keeps every journey in Panel B
cut_km <- suppressWarnings(as.numeric(par$figS1_max_shipping_km))
if (length(cut_km) == 0 || is.na(cut_km)) cut_km <- Inf
box_dat <- dp %>% filter(sea_km <= cut_km) %>%
  select(Freightos = ship_freightos, CCWG = ship_CCWG, Fuel = Road_fuel, `Tonne-km` = Road_weight) %>%
  pivot_longer(everything(), names_to = "Method", values_to = "Emissions")

cols <- c(Road = "#0072B2", Ship = "#E69F00")
fills <- c(Freightos = "#E69F00", CCWG = "#E69F00", Fuel = "#0072B2", `Tonne-km` = "#0072B2")

p1 <- ggplot(line_dat, aes(distance, colour = mode)) +
  geom_linerange(aes(ymin = lower, ymax = upper), linewidth = 0.6, alpha = 0.9) +
  scale_colour_manual(values = cols) +
  (if (is.finite(cut_km)) list(
    geom_vline(xintercept = cut_km, linetype = "dashed", colour = "grey40"),
    annotate("text", x = cut_km, y = Inf, vjust = 1.5, hjust = -0.05, size = 3.5, colour = "grey30",
             label = "Maximum shipping distance\nfor Panel B comparison"))) +
  labs(x = "Total distance covered for delivery (km)", y = expression(kg~CO[2]*"e per ITN"), colour = NULL) +
  theme_classic(base_size = 13) +
  theme(legend.position = c(0.88, 0.88), axis.title = element_text(face = "bold"))

p2 <- ggplot(box_dat, aes(Method, Emissions, fill = Method)) +
  geom_boxplot(width = 0.65, outlier.size = 1) +
  scale_fill_manual(values = fills, guide = "none") +
  labs(x = "Method of estimation", y = expression(kg~CO[2]*"e per ITN")) +
  theme_classic(base_size = 13) +
  theme(axis.title = element_text(face = "bold"), axis.text.x = element_text(angle = 45, hjust = 1))

figS1 <- (p1 | p2) + plot_layout(widths = c(2.5, 1)) + plot_annotation(tag_levels = "A")
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave("outputs/figures/figureS1_method_comparison.png", figS1, width = 12, height = 5, dpi = 300)
