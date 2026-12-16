## Figure 2: cradle-to-export-port emissions of the Tsara products, the
## bottle-to-net recycling scenarios, and (new) delivered emissions of each
## Tsara product and size on the same 58 historical routes.
## A) by scope; B) by activity type; C) raw materials; D) recycled PET content;
## E) delivered kg CO2e per ITN (production + sea + road) by product and size;
## F) transport kg CO2e per ITN by material, showing the packing effect.
## Needs outputs from R/01_calculate_emissions.R for panels E-F.

source("R/functions_emissions.R")
suppressPackageStartupMessages({library(ggplot2); library(patchwork)})
par <- read_parameters()

df <- read_excel(INPUTS, "production_breakdown") %>%
  mutate(Combined = paste(product, size),
         Scope = factor(scope, levels = 1:3, labels = paste("Scope", 1:3)))

bar_theme <- theme_classic() +
  theme(axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 30, hjust = 0.75, vjust = 0.8))
ylab_itn <- labs(y = expression("kg "~CO[2]*"e per ITN"))

## ---- A: by scope ---------------------------------------------------------
totals <- df %>% group_by(Combined) %>% summarise(Total = sum(kg_co2e_per_itn))
panA <- ggplot(df, aes(Combined, kg_co2e_per_itn, fill = Scope)) +
  geom_col(width = 0.8) +
  geom_text(data = totals, aes(Combined, Total, label = round(Total, 1)),
            inherit.aes = FALSE, vjust = -0.4, fontface = "bold", size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  scale_fill_brewer(palette = "Set2") + bar_theme + ylab_itn

## ---- B: by activity type -------------------------------------------------
df$activity_type <- factor(df$activity_type,
  levels = c("Accessories", "Packaging", "Process", "Raw Material", "Freight"))
panB <- ggplot(df, aes(Combined, kg_co2e_per_itn, fill = activity_type)) +
  geom_col(width = 0.8) + labs(fill = "Activity Type") +
  scale_fill_brewer(palette = "Set2") + bar_theme + ylab_itn

## ---- C: raw materials ----------------------------------------------------
raw <- df %>% filter(activity_type == "Raw Material") %>%
  group_by(Combined, item) %>% summarise(kg = sum(kg_co2e_per_itn), .groups = "drop")
raw_tot <- raw %>% group_by(Combined) %>% summarise(Total = sum(kg))
panC <- ggplot(raw, aes(Combined, kg, fill = item)) +
  geom_col(width = 0.8) + labs(fill = "Item") +
  geom_text(data = raw_tot, aes(Combined, Total, label = round(Total, 1)),
            inherit.aes = FALSE, vjust = -0.4, fontface = "bold", size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) + bar_theme + ylab_itn

## ---- D: bottle-to-net (open-loop rPET) -----------------------------------
## EF = EF_virgin x (1 - reduction x recycled content): only the PET chips change.
rpet <- read_excel(INPUTS, "recycled_pet")
reductions <- read_excel(INPUTS, "recycled_pet_reductions")$emissions_factor_reduction_pct
bot <- tidyr::crossing(rpet, reduction = reductions, recycled = seq(0, 100, 10)) %>%
  mutate(kgCO2e_per_net = baseline_kg_co2e_per_net -
           pet_chips_kg_co2e_per_net * (reduction / 100) * (recycled / 100))
write.csv(bot, "outputs/bottle_to_net.csv", row.names = FALSE)
panD <- ggplot(bot, aes(recycled, kgCO2e_per_net, colour = factor(reduction),
                        linetype = size_label, group = interaction(reduction, size_label))) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_linetype_manual(values = c(largest = "solid", smaller = "dashed")) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Percentage recycled content", colour = "Emissions factor reduction (%)",
       linetype = "ITN size") + ylab_itn + theme_minimal()

## ---- E-F: Tsara products delivered on the historical routes ---------------
## Main transport method (conservative = Freightos sea + tonne-km road).
cons <- par$main_transport_method == "conservative"
res <- read.csv("outputs/emissions_by_route.csv") %>%
  filter(product != par$historical_product) %>%
  mutate(sea_kg  = 1000 * (if (cons) sea_freightos_t else sea_ccwg_t) / nets_ordered,
         road_kg = 1000 * (if (cons) road_tkm_t else road_fuel_t) / nets_ordered,
         transport_kg = sea_kg + road_kg)
by_product <- res %>%
  group_by(product, size, material) %>%
  summarise(Production = mean(production_kg_per_net),
            Sea = mean(sea_kg),
            Road = mean(road_kg),
            .groups = "drop") %>%
  pivot_longer(c(Production, Sea, Road), names_to = "Stage", values_to = "kg") %>%
  mutate(Stage = factor(Stage, levels = c("Road", "Sea", "Production")),
         label = paste(product, size))
panE <- ggplot(by_product, aes(label, kg, fill = Stage)) +
  geom_col(width = 0.8) +
  scale_fill_manual(values = c(Production = "grey70", Sea = "#E69F00", Road = "#0072B2")) +
  labs(fill = NULL, subtitle = "Mean transport across the 58 routes (conservative method)") +
  bar_theme + ylab_itn

panF <- ggplot(res, aes(size, transport_kg, fill = product)) +
  geom_boxplot(outlier.size = 0.8) +
  scale_fill_manual(values = c("Tsara Soft" = "#66C2A5", "Tsara Plus" = "#FC8D62",
                               "Tsara Boost" = "#8DA0CB")) +
  labs(x = "ITN size", fill = NULL,
       y = expression("Transport kg "~CO[2]*"e per ITN"),
       subtitle = "Same routes and order sizes; capacity depends on material and net size") +
  theme_classic() + theme(axis.text.x = element_text(angle = 30, hjust = 1))

fig2 <- (panA | panB) / (panC | panD) / (panE | panF) +
  plot_annotation(tag_levels = "A")
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave("outputs/figures/figure2_production_recycling.png", fig2, width = 15, height = 16, dpi = 300)

write.csv(res %>% group_by(product, size, material, net_weight_kg) %>%
            summarise(production_kg = mean(production_kg_per_net),
                      transport_mean_kg = mean(transport_kg),
                      transport_low_kg = quantile(transport_kg, par$summary_quantile_low),
                      transport_high_kg = quantile(transport_kg, par$summary_quantile_high),
                      delivered_mean_kg = production_kg + transport_mean_kg, .groups = "drop"),
          "outputs/tsara_product_comparison.csv", row.names = FALSE)
