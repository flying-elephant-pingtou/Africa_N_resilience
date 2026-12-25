# Standalone potentials precede the country cap. Costs are signed USD per tonne N.
eligible <- s$farm>tol
rotation_area <- with(res,ifelse(eligible & cereal_harvested_area_ha>0 &
  cereal_yield_ton_ha<=cereal_ceiling,cereal_harvested_area_ha*rotation_share,0))
unused <- with(res,pmax(0,collectable_manure_ton_N-manure_applied_to_soils_ton_N))
pv <- with(res,solar_capacity_mw_2025*solar_capacity_factor*hours_year*
  pv_share*N_fraction_NH3/MWh_t_NH3)
potential <- cbind(legume_rotation=rotation_area*rotation_kg_ha[2]/1000,
  local_ammonia=pv,manure_compost=unused*(1-compost_loss[2])*replacement[2])*eligible
rownames(potential) <- ids
# Match country and replaced cereal, then area-weight the per-ha variable cost
# difference. Unmatched budgets have zero central cost, not zero output value.
match_row <- match(paste(d$iso_alpha3,d$Item),paste(budgets$country_iso3,budgets$replaced_crop))
matched <- !is.na(match_row) & d$cereal
delta_ha <- ifelse(matched,budgets$central_usd_per_ha[match_row],0)
rot <- data.frame(iso_alpha3=ids,
  harvested_area_ha=by_id(d$harvested_area_ha*d$cereal,d$iso_alpha3),
  local_paired_area_ha=by_id(d$harvested_area_ha*matched,d$iso_alpha3))
rc <- ratio(by_id(delta_ha*d$harvested_area_ha,d$iso_alpha3),rot$harvested_area_ha)/rotation_kg_ha[2]
emit(data.frame(rot,USD_kg_N=rc),"rotation_costs")
stopifnot(!anyNA(rc[rotation_area>0]))
cost <- cbind(legume_rotation=ifelse(is.na(rc),0,rc*1000),
  local_ammonia=res$distributed_ammonia_cost_usd_per_kg_N*1000,
  manure_compost=manure_usd_t[2])
rownames(cost) <- ids
methods_N <- colnames(potential)
allocate <- function(cap,price,gap) {
  ordered <- order(price,seq_along(price))
  q <- cap[ordered]
  pmin(q,pmax(0,gap-c(0,head(cumsum(q),-1))))[order(ordered)]
}
selected <- potential
for(i in seq_along(ids)) selected[i,] <- allocate(potential[i,],cost[i,],s$farm[i])
restored <- rowSums(selected)
bill <- rowSums(selected*cost)
emit(data.frame(iso_alpha3=ids,potential),"si7_potential_t")
emit(data.frame(iso_alpha3=ids,cost),"fig3_unit_cost_usd_t")
standalone <- pmin(potential,s$farm)
emit(data.frame(iso_alpha3=ids,standalone),"fig3a_single_t")
emit(data.frame(intervention=methods_N,replenished_t=colSums(standalone),
  offset_pct=100*colSums(standalone)/sum(s$farm),
  usd_kg_N=colSums(standalone*cost)/colSums(standalone)/1000),"fig3a_africa")
emit(data.frame(iso_alpha3=ids,selected,recovered_t=restored,offset_pct=100*ratio(restored,s$farm),
  cost_USD=bill,usd_kg_N=ratio(bill,restored)/1000),"fig3b_country")
# Crop effects. First restore N from ammonia and manure, then rotate cereal land.
d$soy_yield <- res$grain_legume_yield_ton_ha[idx]
d$area_share <- ifelse(d$cereal,d$harvested_area_ha/
  by_id(d$harvested_area_ha*d$cereal,d$iso_alpha3)[idx],0)
response <- function(x,amount) {
  n <- sum(amount[2:3])*1000
  share <- if(sum(x$lost_kg)>0) min(1,n/sum(x$lost_kg)) else 0
  y <- yield_at(x,x$shock_rate+share*x$lost_kg/x$harvested_area_ha)
  area <- pmin(x$harvested_area_ha,x$area_share*amount[1]*1000/rotation_kg_ha[2])
  cbind(restored_t=y*x$harvested_area_ha/1000-x$shock_t,
        displaced_t=area*y/1000,soy_t=area*x$soy_yield,area_ha=area)
}
rows <- split(seq_len(nrow(d)),d$iso_alpha3)
effect <- matrix(0,nrow(d),4,dimnames=list(NULL,c("restored_t","displaced_t","soy_t","area_ha")))
for(i in ids) effect[rows[[i]],] <- response(d[rows[[i]],],selected[i,])
immediate <- factors*(effect[,1]-effect[,2])+soy_factors*effect[,3]
two_period <- immediate+factors*effect[,2]*following_gain[2]
emit(cbind(d[c("iso_alpha3","Item.Code")],effect,two_period),"fig3c_crop")
emit(data.frame(metric=names(total_loss),loss=total_loss,immediate=colSums(immediate),
  with_following=colSums(two_period),immediate_pct=100*colSums(immediate)/total_loss,
  with_following_pct=100*colSums(two_period)/total_loss),"fig3c_deterministic")
emit(data.frame(iso_alpha3=ids,synthetic_kt=(ct$Application_2023_ton-s$farm+selected[,2])/1000,
  manure_kt=res$manure_kt+selected[,3]/1000,fixation_kt=res$fixation_kt+selected[,1]/1000),"si5_budget")
water <- getcsv("water")
water$demand_m3 <- potential[water$iso_alpha3,2]*water_m3_t
water$share_pct <- with(water,100*demand_m3/(total_freshwater_withdrawal_bcm_yr*1e9*
  agricultural_withdrawal_share_pct/100))
emit(water,"si9_water")
