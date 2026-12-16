## Figure 1: transportation emissions for the past decade of ITN campaigns
## into Africa, using the original (historical) PMI routes and net classes.
## A) distance travelled per journey; B) kg CO2e per ITN delivered by class;
## C) cumulative kt CO2e from AMP distribution counts, 2015-2024.
## Panels B-C use one transport method: the conservative one (Freightos sea +
## tonne-km road) for the main figure, and the less conservative one (CCWG +
## fuel) for a supplementary version. Historical routes use the packaging in
## historical_routes_packaging; Panel C switches packaging at bale_standard_year.
## Needs outputs from R/01_calculate_emissions.R.

source("R/functions_emissions.R")
suppressPackageStartupMessages({library(ggplot2); library(patchwork)})

inp <- read_inputs()
par <- inp$par
historical_all <- read.csv("outputs/emissions_historical.csv", check.names = FALSE) %>%
  filter(packaging == par$historical_routes_packaging)
decade_all <- read.csv("outputs/emissions_by_year_class.csv")

class_cols <- c("Pyrethroid only" = "#2C7FB8", "Pyrethroid-PBO" = "#D95F0E",
                "Pyrethroid-Pyrrole" = "#B23AEE")

## ---- Panel A: distances (all journeys) ------------------------------------
dist <- inp$journeys %>%
  mutate(Ship = coalesce(sea_nm, 0) * par$nm_to_km,
         Road = coalesce(land_km_origin, 0) + coalesce(land_km_destination, 0),
         Total = Ship + Road)

hist_panel <- function(d, var, fill, title, bins, tag = NULL, xlab = "") {
  ggplot(d, aes(.data[[var]])) +
    geom_histogram(bins = bins, fill = fill, colour = "white") +
    labs(x = xlab, y = if (is.null(tag)) "" else "Frequency", title = title, tag = tag) +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}
panel1 <- hist_panel(dist, "Total", "grey70", "Total", 40, "A", "Distance travelled (km)") |
  (hist_panel(dist, "Ship", "#2C7218", "Ship", 20) /
     hist_panel(dist, "Road", "#DEB887", "Road", 20))

make_figure1 <- function(method, file) {
  historical <- mutate(historical_all, per_net = .data[[method_column(method)]])
  decade <- filter(decade_all, method == !!method)
  ## ---- Panel B: kg CO2e per ITN delivered, by class --------------------------
  x_lim <- range(historical$per_net)
  p_all <- ggplot(historical, aes(per_net)) +
    geom_histogram(bins = 40, fill = "grey70", colour = "white") +
    labs(x = expression("kg CO"[2]*"e per ITN delivered"), y = "Frequency",
         title = "Total", tag = "B") +
    theme_minimal(base_size = 12) + coord_cartesian(xlim = x_lim)
  class_hist <- function(cl) {
    ggplot(filter(historical, itn_class == cl), aes(per_net)) +
      geom_histogram(bins = 20, fill = class_cols[[cl]], colour = "white") +
      labs(title = cl) + theme_minimal(base_size = 10) +
      theme(axis.title = element_blank()) + coord_cartesian(xlim = x_lim)
  }
  panel2 <- p_all | (class_hist("Pyrethroid only") / class_hist("Pyrethroid-PBO") /
                       class_hist("Pyrethroid-Pyrrole"))

  ## ---- Panel C: cumulative emissions by class --------------------------------
  cum <- decade %>%
    mutate(itn_class = factor(itn_class, levels = names(class_cols))) %>%
    arrange(itn_class, year) %>%
    group_by(itn_class) %>%
    mutate(across(c(mid_kt, low_kt, high_kt), cumsum)) %>%
    group_by(year) %>%
    ## stack the classes: each band sits on top of the previous classes
    mutate(top = cumsum(mid_kt), bottom = top - mid_kt,
           low_top = bottom + low_kt, high_top = bottom + high_kt) %>%
    ungroup()

  panel3 <- ggplot(cum, aes(year)) +
    geom_ribbon(aes(ymin = bottom, ymax = top, fill = itn_class), alpha = 0.25) +
    geom_line(aes(y = low_top, colour = itn_class), linetype = "dashed", linewidth = 0.8) +
    geom_line(aes(y = high_top, colour = itn_class), linetype = "dashed", linewidth = 0.8) +
    scale_fill_manual(values = class_cols, name = NULL) +
    scale_colour_manual(values = class_cols, name = NULL) +
    scale_x_continuous(breaks = seq(min(cum$year), max(cum$year), 2)) +
    labs(x = "Year", y = expression("Cumulative ktCO"[2]*"e emissions"), tag = "C") +
    theme_minimal(base_size = 12) + theme(legend.position = "bottom")

  fig1 <- wrap_plots(panel1, panel2, panel3, widths = c(1, 1, 1))
  dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
  ggsave(file, fig1, width = 16, height = 5.5, dpi = 300)

  ## ---- Numbers quoted in the Results text ------------------------------------
  cat("\n==", method, "==\n")
  cat(sprintf("Journeys: %d; distance %0.f-%0.f km (road %0.f-%0.f, sea %0.f-%0.f)\n",
              nrow(dist), min(dist$Total), max(dist$Total), min(dist$Road), max(dist$Road),
              min(dist$Ship), max(dist$Ship)))
  cat(sprintf("Routes with order sizes: %d; transport %.2f-%.2f kg CO2e per ITN delivered\n",
              nrow(historical), min(historical$per_net), max(historical$per_net)))
  cat(sprintf("Mean %.3f kg CO2e per ITN\n", mean(historical$per_net)))
  print(table(historical$itn_class))
  print(decade %>% group_by(itn_class) %>%
          summarise(nets = sum(nets), kt = sum(mid_kt), low = sum(low_kt), high = sum(high_kt)))
  cat(sprintf("Decade total %.1f kt CO2e (%.0f - %.0f)\n",
              sum(decade$mid_kt), sum(decade$low_kt), sum(decade$high_kt)))
  invisible(historical)
}

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
historical <- make_figure1(par$main_transport_method,
                           "outputs/figures/figure1_transport_history.png")
supp <- setdiff(c("conservative", "less_conservative"), par$main_transport_method)
make_figure1(supp, "outputs/figures/figureS_transport_history_less_conservative.png")

## Share of cradle-to-warehouse emissions from manufacture (Discussion):
## manufacture vs. transport (main method), using the smallest Tsara total.
manuf <- min(inp$products$production_scope1_kg_per_net + inp$products$production_scope2_kg_per_net +
               inp$products$production_scope3_kg_per_net, na.rm = TRUE)
tr <- historical$per_net
cat(sprintf("Manufacture share: %.0f%% (%.0f%% - %.0f%%)\n",
            100 * manuf / (manuf + mean(tr)), 100 * manuf / (manuf + max(tr)),
            100 * manuf / (manuf + min(tr))))
