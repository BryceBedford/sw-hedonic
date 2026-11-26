# Hedonic regressions, implicit prices, and predicted values by house type.
# Run after 01_build_data.R (or use run_all.R).

# Regressions ----
# base category is detached single family; HC1 standard errors, plus a
# tract-clustered version of the main model (only 6 clusters, so treat it as a rough check)

main_formula <- lnP ~ lnLAND_AREA + BEDS + BATHS +
  RRSF + RSDSF + RCG + RCH + RCV +
  HOMESTEAD + AOP + DMS + lnMHI + PBP + PHP

no_garage <- filter(parcels, USECODE != use_codes["RCG"])

models <- list(
  "(1) Assignment"              = feols(update(main_formula, . ~ . + lnPTP), parcels, vcov = "hetero"),
  "(2) Main"                    = feols(main_formula, parcels, vcov = "hetero"),
  "(3) Main, clustered"         = feols(main_formula, parcels, cluster = ~TRACT),
  "(4) PTP = rate x value"      = feols(update(main_formula, . ~ . + lnPTP_rate), parcels, vcov = "hetero"),
  "(5) Land value"              = feols(update(main_formula, . ~ . + lnLAND_VAL), parcels, vcov = "hetero"),
  "(6) Assignment + land value" = feols(update(main_formula, . ~ . + lnPTP + lnLAND_VAL), parcels, vcov = "hetero"),
  "(7) Main, no garage units"   = feols(update(main_formula, . ~ . - RCG), no_garage, vcov = "hetero")
)

coef_labels <- c(
  "lnPTP"       = "ln Property tax payment",
  "lnPTP_rate"  = "ln Property tax payment (rate x value)",
  "lnLAND_VAL"  = "ln Land value",
  "lnLAND_AREA" = "ln Land area",
  "BEDS"        = "Bedrooms",
  "BATHS"       = "Bathrooms",
  "RRSF"        = "Row, single family",
  "RSDSF"       = "Semi-detached, single family",
  "RCG"         = "Condo, garage",
  "RCH"         = "Condo, horizontal",
  "RCV"         = "Condo, vertical",
  "HOMESTEAD"   = "Homestead exemption",
  "AOP"         = "Age of property (years)",
  "DMS"         = "Distance to Metro (miles)",
  "lnMHI"       = "ln Median household income",
  "PBP"         = "% Black population",
  "PHP"         = "% Hispanic population",
  "(Intercept)" = "Constant"
)

modelsummary(
  models,
  coef_map = coef_labels,
  stars    = c("*" = .10, "**" = .05, "***" = .01),
  gof_map  = c("nobs", "r.squared", "adj.r.squared"),
  title    = "Hedonic regression of ln assessed value, SW DC",
  notes    = c("Base category: detached single-family.",
               "Robust SEs; model 3 clusters by census tract (6 tracts).",
               "Model 7 drops the 499 garage condominium units.",
               paste("Tract race and income:", tract_source)),
  output   = "output/table2_regressions.html"
)


# Implicit prices ----
# percent effect = 100 * (exp(b) - 1). Dollar effects are at the sample median
# value: +10% for the log variables, +0.1 mile for Metro distance, +1 otherwise

m_main <- models[["(2) Main"]]
est    <- parcels[obs(m_main), ]
median_value <- median(est$NEWTOTAL)

effects <- tibble(
  variable   = names(coef(m_main)),
  coef       = coef(m_main),
  se_robust  = se(m_main),
  se_cluster = se(models[["(3) Main, clustered"]]),
  pct_effect = 100 * (exp(coef) - 1)
) |>
  mutate(
    dollar_effect = case_when(
      variable %in% c("lnLAND_AREA", "lnMHI") ~ median_value * (1.1^coef - 1),
      variable == "DMS"                       ~ median_value * (exp(0.1 * coef) - 1),
      variable == "(Intercept)"               ~ NA_real_,
      TRUE                                    ~ median_value * (exp(coef) - 1)
    ),
    dollar_effect = round(dollar_effect, -2),
    variable      = recode(variable, !!!coef_labels)
  )

print(effects, n = Inf)
write_csv(effects, "output/table3_percent_effects.csv")

# PTP is close to a linear function of assessed value, which is why model 1 fits so well
print(count(parcels, PTP_imputed))
print(count(parcels, TAXRATE))
print(c(
  ptp      = cor(parcels$lnP, parcels$lnPTP,      use = "complete.obs"),
  ptp_rate = cor(parcels$lnP, parcels$lnPTP_rate, use = "complete.obs")
))


# Predicted value by house type ----
# same 2 bed / 2 bath home (median lot, age, and Metro distance; average tract
# characteristics) priced as each building type, with Duan's smearing correction

smear <- mean(exp(resid(m_main)))

standard_home <- tibble(
  lnLAND_AREA = median(est$lnLAND_AREA), BEDS = 2, BATHS = 2,
  HOMESTEAD = 0, AOP = median(est$AOP), DMS = median(est$DMS),
  lnMHI = mean(est$lnMHI), PBP = mean(est$PBP), PHP = mean(est$PHP),
  RRSF = 0, RSDSF = 0, RCG = 0, RCH = 0, RCV = 0
)

house_type_list <- tribble(
  ~house_type,                      ~dummy,  ~code,
  "Detached, single family (base)", NA,      12,
  "Semi-detached, single family",   "RSDSF", 13,
  "Row, single family",             "RRSF",  11,
  "Condo, horizontal",              "RCH",   16,
  "Condo, vertical",                "RCV",   17
)

house_types <- pmap_dfr(house_type_list, function(house_type, dummy, code) {
  nd <- standard_home
  if (!is.na(dummy)) nd[[dummy]] <- 1
  sub <- filter(parcels, USECODE == code)
  tibble(house_type,
         parcels         = nrow(sub),
         median_beds     = median(sub$BEDS, na.rm = TRUE),
         median_baths    = median(sub$BATHS, na.rm = TRUE),
         median_value    = median(sub$NEWTOTAL),
         predicted_value = round(exp(predict(m_main, newdata = nd)) * smear, -3))
})

print(house_types)
write_csv(house_types, "output/table6_house_types.csv")
