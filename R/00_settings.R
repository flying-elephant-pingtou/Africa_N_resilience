# 2023 production and use, 2025 installed PV. All masses in metric tonnes unless labelled.
rates <- c(.25, .50, .75)
n_suppliers <- 10L
score_weights <- c(flow=.50, reach=.10, backbone=.30, concentrated=.10)
tol <- .001
max_iterations <- 200L
kcal_day <- 2100
protein_g_day <- 52.5
pv_share <- .10
hours_year <- 8760
MWh_t_NH3 <- 15.112985
N_fraction_NH3 <- .8235
compost_loss <- c(.20,.30,.40)
replacement <- c(.30,.40,.50)
manure_usd_t <- c(1550,1807.5,2065)
rotation_share <- .10
rotation_kg_ha <- c(20,26,30)
following_gain <- c(.36,.43,.52)
chunks <- 10L
draws <- 1000L
price_seed <- 20260731L
cereal_ceiling <- 5
water_m3_t <- 1.93
price_cv <- .30
