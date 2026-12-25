# Fixed random inputs preserve the original draws across languages and platforms.
tri <- function(u,b) {
  lo <- b[1]
  hi <- b[3]
  m <- min(hi,max(lo,b[2]))
  if(lo==hi) return(rep(m,length(u)))
  ifelse(u<(m-lo)/(hi-lo),lo+sqrt(u*(hi-lo)*(m-lo)),
    hi-sqrt((1-u)*(hi-lo)*(hi-m)))
}
ci <- function(x) setNames(as.numeric(quantile(x,c(.025,.5,.975))),
                            c("lower","median","upper"))
u <- parfile("intervention_draw_inputs")
stopifnot(nrow(u)==draws)
proxy <- ifelse(u$sign<.5,-1,1)*budgets$upper_usd_per_ha[1]*(1-sqrt(1-u$distance))
Nha <- tri(u$effective,rotation_kg_ha)
manfrac <- (1-tri(u$compost,compost_loss))*tri(u$frv,replacement)
manprice <- tri(u$manure_cost,manure_usd_t)
used <- spent <- numeric(draws)
for(i in which(eligible)) {
  id <- ids[i]
  j <- match(id,rot$iso_alpha3)
  usd_ha <- rep(0,draws)
  if(rotation_area[i]>0) {
    usd_ha <- rc[i]*rotation_kg_ha[2]+proxy*(1-rot$local_paired_area_ha[j]/rot$harvested_area_ha[j])
    for(k in which(budgets$country_iso3==id)) {
      bounds <- as.numeric(budgets[k,3:5])
      if(bounds[1]==bounds[3]) next
      area <- sum(d$harvested_area_ha[d$iso_alpha3==id & d$Item==budgets$replaced_crop[k]])
      usd_ha <- usd_ha+area/rot$harvested_area_ha[j]*(tri(u[[id]],bounds)-bounds[2])
    }
  }
  cf <- price <- numeric(draws)
  if(pv[i]>0) {
    cf <- u[[paste0("cf_",id)]]
    price <- u[[paste0("cost_",id)]]
    stopifnot(length(cf)==draws,length(price)==draws)
  }
  cap <- cbind(rotation_area[i]*Nha/1000,pv[i]*cf,unused[i]*manfrac)
  pr <- cbind(1000*usd_ha/Nha,cost[i,2]*price,manprice)
  # Subtract all cheaper quantities. Break any ties in the order of the columns.
  for(k in 1:3) {
    remaining <- rep(s$farm[i],draws)
    for(j in setdiff(1:3,k)) remaining <- remaining-cap[,j]*
       (pr[,j]<pr[,k] | (pr[,j]==pr[,k] & j<k))
    q <- pmin(cap[,k],pmax(0,remaining))
    used <- used+q
    spent <- spent+q*pr[,k]
  }
}
cost_mc <- data.frame(mitigation_pct=100*used/sum(s$farm),usd_kg_N=spent/used/1000)
emit(cost_mc,"fig3b_draws")
emit(data.frame(metric=names(cost_mc),point=c(100*sum(restored)/sum(s$farm),
  sum(bill)/sum(restored)/1000),t(sapply(cost_mc,ci))),"fig3b_africa")

# Resample a common year across countries. Use an area-weighted African profile
# if an observation series was unmatched in the figure's country-name lookup.
soy <- getcsv("soybean")
years <- 2019:2023
y <- subset(soy,Element=="Yield")
a <- lookup(subset(soy,Element=="Area harvested"),y$Area,"Area")
cols <- paste0("Y",years)
Y <- as.matrix(y[cols])/1000
A <- as.matrix(a[cols])
africa_y <- sapply(seq_along(years),function(k) {
  ok <- which(Y[,k]>0 & A[,k]>0)
  weighted.mean(Y[ok,k],A[ok,k])
})
food <- parfile("food_draw_inputs")
gain <- food$following_cereal_yield_gain_fraction
year <- match(food$sampled_soybean_yield_year,years)
new_soy <- matrix(0,draws,3)
for(i in ids) {
  j <- rows[[i]]
  if(!sum(effect[j,4])) next
  profile <- Y[match(i,y$iso_alpha3),]
  profile[!is.finite(profile)|profile<=0] <- NA
  if(all(is.na(profile))) profile <- africa_y
  profile[is.na(profile)] <- mean(profile,na.rm=TRUE)
  new_soy <- new_soy+outer(profile[year]/mean(profile),colSums(soy_factors[j,1:3,drop=FALSE]*effect[j,3]))
}
group_names <- c("All crops","Cereals","Soybean")
group_sum <- function(x) c(sum(x),sum(x[d$cereal]),sum(x[d$Category=="Soybean"]))
calc_food <- function(k) {
  existing <- group_sum(effect[,1]*factors[,k])
  displaced <- group_sum(effect[,2]*factors[,k])
  (outer(rep(1,draws),existing)+outer(gain-1,displaced)+outer(new_soy[,k],c(1,0,1)))*
    100/total_loss[k]
}
# Price uncertainty is separate. The published centre is deterministic for USD.
set.seed(price_seed)
sigma <- sqrt(log1p(price_cv^2))
multiplier <- function() rlnorm(nrow(d),-sigma^2/2,sigma)[d$price_draw_order]
value_mc <- t(replicate(draws,{
  price <- multiplier()*d$producer_price_usd_t
  new_value <- sum(multiplier()*d$soybean_proxy_price_usd_t*effect[,3])
  net <- (effect[,1]-effect[,2]*(1-following_gain[2]))*price
  (group_sum(net)+new_value*c(1,0,1))*100/sum(d$lost_t*price)
}))
value_point <- (group_sum((effect[,1]-effect[,2]*(1-following_gain[2]))*d$producer_price_usd_t)+
  sum(effect[,3]*d$soybean_proxy_price_usd_t)*c(1,0,1))*100/total_loss[4]
mats <- c(lapply(1:3,calc_food),list(value_mc))
metrics <- c("Production","Calorie","Protein","Economic value")
intervals <- do.call(rbind,lapply(1:4,function(k) {
  z <- t(apply(mats[[k]],2,ci))
  data.frame(group=group_names,metric=metrics[k],point=if(k==4)value_point else z[,2],z)
}))
emit(intervals,"fig3c_intervals")
