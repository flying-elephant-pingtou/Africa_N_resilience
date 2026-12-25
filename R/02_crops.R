# Invert the quadratic fit, then shift rates under national mass balance.
# The fitted Mitscherlich functions are used for proportional yield responses.
h <- getcsv("harvest")
key <- function(x) paste(x$iso_alpha3,x$Item.Code)
aligned <- function(z) {
  stopifnot(!anyDuplicated(key(z)),setequal(key(h),key(z)))
  z[match(key(h),key(z)),-(1:2)]
}
# Scale each reference curve by the country's three water-regime weights.
clim <- lookup(getcsv("climate"),ids)
ir <- with(clim,pmin(.95,pmax(0,primary_irrigated_1000ha/cropland_1000ha)))
arid <- with(clim,ifelse(is.na(asi_mean_percent),.5,pmin(.95,pmax(0,asi_mean_percent/100))))
weights <- cbind(irrigated=ir,rainfed_humid=(1-ir)*(1-arid),rainfed_arid=(1-ir)*arid)
reg <- lookup(parfile("regimes"),colnames(weights),"water_regime")
ys <- as.numeric(weights %*% reg$yield_scale)
ns <- as.numeric(weights %*% reg$n_response_scale)
curves <- parfile("crop_curves")
fit <- lookup(curves,h$Item.Code,"Item.Code")
ix <- match(h$iso_alpha3,ids)
d <- cbind(h,fit[c("assignment_type","source_Item.Code","n_max_kg_ha")],
  country_intercept=fit$intercept*ys[ix],country_linear=fit$linear*ns[ix],
  country_quadratic=fit$quadratic*ns[ix],country_mitscherlich_y0=fit$mitscherlich_y0*ys[ix],
  country_mitscherlich_a=fit$mitscherlich_a*ns[ix],country_mitscherlich_k=fit$mitscherlich_k,
  aligned(mapping))
emit(data.frame(iso_alpha3=ids,weights,ys,ns),"si3_water_weights")

stopifnot(!anyDuplicated(key(d)),all(d$harvested_area_ha>0))
d$inverse <- with(d,mapply(function(y,b,l,q,m)
  optimize(function(n) (max(0,b+l*n+q*n^2)-y)^2,c(0,if(m>0)m else 200))$minimum,
  observed_yield_kg_ha,country_intercept,country_linear,country_quadratic,n_max_kg_ha))
d$rate <- 0
for(i in seq_along(ids)) {
  j <- which(d$iso_alpha3==ids[i])
  v <- d$inverse[j]
  upper <- pmax(300,d$n_max_kg_ha[j])
  bounded <- function(delta) pmin(upper,pmax(0,v+delta))
  error <- function(delta) sum(d$harvested_area_ha[j]*bounded(delta))-targets[i]
  d$rate[j] <- bounded(uniroot(error,c(min(-v)-1,max(upper-v)+1),tol=1e-10)$root)
}
d$N_kg <- d$rate*d$harvested_area_ha
stopifnot(max(abs(by_id(d$N_kg,d$iso_alpha3)-targets))<.01)
idx <- match(d$iso_alpha3,ids)
d$lost_kg <- pmin(d$N_kg,s$farm[idx]*1000*d$N_kg/targets[idx])
d$shock_rate <- pmax(0,d$rate-d$lost_kg/d$harvested_area_ha)
curve <- function(x,n) with(x,country_mitscherlich_y0+
  country_mitscherlich_a*(-expm1(-country_mitscherlich_k*n)))
yield_at <- function(x,n) x$observed_yield_kg_ha*
  pmin(1,pmax(0,curve(x,n)/curve(x,x$rate)))
d$base_t <- d$observed_yield_kg_ha*d$harvested_area_ha/1000
d$shock_t <- yield_at(d,d$shock_rate)*d$harvested_area_ha/1000
d$lost_t <- d$base_t-d$shock_t
d$cereal <- d$Category %in% c("Maize","Rice","Wheat","Other Cereals","Cereals")
# One tonne of harvested product, adjusted for the share entering the food supply.
factors <- with(d,cbind(tonnes=1,kcal=1000*food_use_share*kcal_per_kg_food,
  protein_t=food_use_share*protein_g_per_kg_food/1000,USD=producer_price_usd_t))
soy_factors <- with(d,cbind(tonnes=1,kcal=1000*soybean_food_use_share*soybean_kcal_per_kg_food,
  protein_t=soybean_food_use_share*soybean_protein_g_per_kg_food/1000,USD=soybean_proxy_price_usd_t))
loss <- factors*d$lost_t
total_loss <- colSums(loss)
emit(cbind(d[c("iso_alpha3","Item.Code","Item","Category","rate","shock_rate","base_t","shock_t","lost_kg")],loss),"fig2_crop_loss")
grouped <- function(mat,groups) aggregate(as.data.frame(mat),groups,sum)
res <- lookup(getcsv("resources"),ids)
bnf <- getcsv("fixation")
res$fixation_kt <- by_id(bnf$kg_ha*bnf$Y2023,bnf$iso_alpha3)/1e6
res$manure_kt <- res$manure_applied_to_soils_ton_N/1000
res$cereal_harvested_area_ha <- by_id(d$harvested_area_ha*d$cereal,d$iso_alpha3)
country_sum <- function(mat) apply(mat,2,by_id,group=d$iso_alpha3)
baseline <- country_sum(factors*d$base_t)
national <- data.frame(iso_alpha3=ids,country_sum(loss))
national$production_loss_pct <- 100*national$tonnes/baseline[,"tonnes"]
national$energy_person_years <- national$kcal/(365*kcal_day)
national$protein_person_years <- national$protein_t*1e6/(365*protein_g_day)
national$worker_years <- national$USD*res$ag_employment/baseline[,"USD"]
emit(national[order(-national$tonnes),],"fig2d_country")
emit(data.frame(iso_alpha3=ids,baseline),"ed3_baseline")
