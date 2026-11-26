# Spatial dependence: Moran's I, a spatial lag model, and maps.
# Run after 03_price_index.R (or use run_all.R).

# Weights ----
# neighbors = all parcels within 0.15 miles, row-standardized. Coordinates are
# converted to miles on a flat local projection, which is fine at this scale.

lat0 <- mean(est$LATITUDE) * pi / 180
xy   <- cbind(est$LONGITUDE * 69.172 * cos(lat0), est$LATITUDE * 69.0)

D <- as.matrix(dist(xy))
W <- (D <= 0.15) * 1
diag(W) <- 0
W <- W / rowSums(W)
rm(D)


# Moran's I ----
# analytic version under the normality assumption

morans_i <- function(e, W) {
  n  <- length(e)
  z  <- e - mean(e)
  I  <- as.numeric(t(z) %*% W %*% z / sum(z^2))
  S0 <- n
  S1 <- 0.5 * sum((W + t(W))^2)
  S2 <- sum((rowSums(W) + colSums(W))^2)
  EI <- -1 / (n - 1)
  VI <- (n^2 * S1 - n * S2 + 3 * S0^2) / ((n^2 - 1) * S0^2) - EI^2
  c(I = I, expected = EI, z = (I - EI) / sqrt(VI))
}

stopifnot(identical(obs(m_main), obs(fe_model)))   # same parcels in both models

moran_results <- rbind(
  "ln assessed value"       = morans_i(est$lnP, W),
  "Model 2 residuals"       = morans_i(resid(m_main), W),
  "Fixed effects residuals" = morans_i(resid(fe_model), W)
)
print(moran_results)


# Spatial lag model ----
# S2SLS (Kelejian and Prucha 1998): instrument W*lnP with WX and W^2X, robust SEs

rhs_vars <- c("lnLAND_AREA", "BEDS", "BATHS", "RRSF", "RSDSF", "RCG", "RCH", "RCV",
              "HOMESTEAD", "AOP", "DMS", "lnMHI", "PBP", "PHP")

y  <- est$lnP
X  <- cbind(const = 1, as.matrix(est[, rhs_vars]))
WX <- W %*% X[, -1]
H  <- cbind(X, WX, W %*% WX)                 # instruments
Z  <- cbind(rho = as.vector(W %*% y), X)     # regressors incl. spatial lag

Z_hat <- qr.fitted(qr(H), Z)
b_sar <- solve(crossprod(Z_hat, Z), crossprod(Z_hat, y))
u     <- as.vector(y - Z %*% b_sar)

bread <- solve(crossprod(Z_hat))
V_sar <- bread %*% crossprod(Z_hat * u) %*% bread * nrow(Z) / (nrow(Z) - ncol(Z))

spatial_lag <- tibble(term = rownames(b_sar),
                      coef = as.vector(b_sar),
                      se   = sqrt(diag(V_sar)),
                      t    = coef / se)
print(spatial_lag, n = Inf)

message("pseudo R2: ", round(1 - sum(u^2) / sum((y - mean(y))^2), 3))
print(morans_i(u, W))   # dependence left in the residuals

write_csv(spatial_lag, "output/table8_spatial_lag.csv")


# Maps ----
# housing units only; garage spaces would swamp the color scale

map_data <- est |>
  mutate(resid = resid(m_main)) |>
  filter(USECODE != use_codes["RCG"]) |>
  mutate(value_class = cut(NEWTOTAL, c(0, 150e3, 300e3, 500e3, 1e6, Inf),
                           labels = c("Under $150K", "$150K to $300K", "$300K to $500K",
                                      "$500K to $1M", "Over $1M")))

sw_tracts <- filter(tracts, TRACT %in% unique(est$TRACT))

base_map <- ggplot() +
  geom_sf(data = sw_tracts, fill = "#F4F2EC", colour = "grey40") +
  geom_sf(data = metro, shape = 17, size = 2.5) +
  coord_sf(xlim = range(map_data$LONGITUDE) + c(-0.006, 0.008),
           ylim = range(map_data$LATITUDE)  + c(-0.004, 0.006)) +
  theme_void(base_size = 11)

value_map <- base_map +
  geom_point(data = map_data, aes(LONGITUDE, LATITUDE, colour = value_class), size = 0.8) +
  scale_colour_viridis_d(name = "Assessed value") +
  labs(title = "Assessed value, housing units, SW DC")
ggsave("output/figure2a_value_map.png", value_map, width = 6, height = 8, dpi = 300)

resid_map <- base_map +
  geom_point(data = map_data,
             aes(LONGITUDE, LATITUDE, colour = pmax(pmin(resid, 0.75), -0.75)),
             size = 0.8) +
  scale_colour_gradient2(name = "Residual\n(log points)", low = "#2166AC",
                         mid = "white", high = "#B2182B", midpoint = 0) +
  labs(title = "Model 2 residuals, SW DC")
ggsave("output/figure2b_residual_map.png", resid_map, width = 6, height = 8, dpi = 300)
