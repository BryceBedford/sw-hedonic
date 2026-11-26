# Run the full analysis from the project root (open sw-hedonic.Rproj first).
# Raw data goes in data/raw/; see data/raw/README.md for the downloads.

scripts <- c(
  "R/01_build_data.R",
  "R/02_hedonic_models.R",
  "R/03_price_index.R",
  "R/04_race_and_location.R",
  "R/05_spatial.R"
)

for (s in scripts) {
  message("\n---- ", s)
  source(s)
}

message("\nDone. Tables and figures are in output/")
