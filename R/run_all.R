# Run the full pipeline from the repo root: Rscript R/run_all.R
scripts <- c(
  "R/01_calculate_emissions.R",
  "R/check_against_spreadsheet.R",
  "R/fig1_transport_history.R",
  "R/figS1_method_comparison.R",
  "R/fig2_production_recycling.R",
  "R/fig4_mca.R",
  "R/tableS_assumptions.R"
)
for (s in scripts) {
  message("== ", s)
  source(s, local = new.env())
}
