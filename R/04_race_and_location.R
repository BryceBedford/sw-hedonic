# How the tract race coefficients respond to income and Metro access controls.
# Run after 02_hedonic_models.R (or use run_all.R).
#
# (A) race only, (B) + income, (C) + Metro distance instead of income,
# (2) the main model with both. All with tract-clustered SEs.

structure_vars <- "lnLAND_AREA + BEDS + BATHS + RRSF + RSDSF + RCG + RCH + RCV + HOMESTEAD + AOP"

race_fit <- function(extra) {
  feols(as.formula(paste("lnP ~", structure_vars, "+ PBP + PHP", extra)),
        data = parcels, cluster = ~TRACT)
}

race_models <- list(
  "(A) Structure + race"               = race_fit(""),
  "(B) A + ln income"                  = race_fit("+ lnMHI"),
  "(C) A + Metro distance (no income)" = race_fit("+ DMS"),
  "(2) Main: A + income + distance"    = models[["(3) Main, clustered"]]
)

modelsummary(
  race_models,
  coef_map = c("PBP"   = "% Black population",
               "PHP"   = "% Hispanic population",
               "lnMHI" = "ln Median household income",
               "DMS"   = "Distance to Metro (miles)"),
  stars    = c("*" = .10, "**" = .05, "***" = .01),
  gof_map  = list(list(raw = "nobs",      clean = "N",  fmt = 0),
                  list(raw = "r.squared", clean = "R2", fmt = 4)),
  title    = "Tract composition coefficients under alternative tract controls",
  notes    = "All models include the ten structural variables. Tract-clustered SEs (6 clusters).",
  output   = "output/table7_race_models.html"
)

# tract-level view (one row per tract), unlike the parcel-level correlation table
tract_patterns <- parcels |>
  group_by(TRACT) |>
  summarise(PBP = first(PBP), PHP = first(PHP), MHI = first(MHI),
            mean_DMS = mean(DMS), median_value = median(NEWTOTAL))

print(tract_patterns)

print(with(tract_patterns, c(
  black_vs_metro    = cor(PBP, mean_DMS),
  black_vs_income   = cor(PBP, log(MHI)),
  hispanic_vs_metro = cor(PHP, mean_DMS)
)))
