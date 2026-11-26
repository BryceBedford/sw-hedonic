# Tract price index from a tract fixed effects model.
# Run after 02_hedonic_models.R (or use run_all.R).
#
# Index = 100 * exp(tract effect - parcel-weighted mean effect), so 100 is the
# geometric mean location premium for SW.

fe_model <- feols(
  lnP ~ lnLAND_AREA + BEDS + BATHS + RRSF + RSDSF + RCG + RCH + RCV +
    HOMESTEAD + AOP | TRACT,
  data = parcels, vcov = "hetero"
)

tract_fe <- fixef(fe_model)$TRACT
names(tract_fe) <- str_pad(names(tract_fe), 6, pad = "0")   # fixest drops the leading zeros
tract_n <- table(parcels$TRACT)[names(tract_fe)]

tract_summary <- parcels |>
  group_by(TRACT) |>
  summarise(median_value    = median(NEWTOTAL),
            miles_to_metro  = mean(DMS),
            nearest_station = names(which.max(table(near_station))))

price_index <- tibble(
  TRACT       = names(tract_fe),
  tract_label = paste("Tract", as.numeric(TRACT) / 100),
  parcels     = as.integer(tract_n),
  index       = 100 * exp(tract_fe - weighted.mean(tract_fe, tract_n))
) |>
  left_join(tract_summary, by = "TRACT") |>
  arrange(desc(index))

print(price_index)
write_csv(price_index, "output/table4_price_index.csv")

index_plot <- ggplot(price_index, aes(x = reorder(tract_label, index), y = index)) +
  geom_col(fill = "#1E2761", width = 0.7) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey50") +
  geom_text(aes(label = round(index, 1)), hjust = -0.2, size = 3.5) +
  coord_flip(ylim = c(0, max(price_index$index) * 1.12)) +
  labs(x = NULL,
       y = "Price index (SW geometric mean = 100)",
       title = "Location premium for an identical property",
       subtitle = "SW DC census tracts, tract fixed effects model") +
  theme_minimal(base_size = 12)

ggsave("output/figure1_price_index.png", index_plot, width = 7, height = 4, dpi = 300)
