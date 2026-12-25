# Displayed countries are selected by lost tonnes. Aggregate smaller losses
# before computing the rate, and add worker equivalents after conversion.
major <- national$tonnes>=5e5
label <- ifelse(major,ids,"Other affected countries")
keep <- which(eligible)
g <- grouped(cbind(national[keep,c("tonnes","kcal","protein_t","USD","energy_person_years",
  "protein_person_years","worker_years")],base_t=baseline[keep,1]),list(country=label[keep]))
g$rate_pct <- 100*g$tonnes/g$base_t
emit(g[order(g$country=="Other affected countries",-g$tonnes),],"fig2d_grouped")
# The display classification places karite nuts with other oilseeds.
# Keep the original proxy assignment for the response calculation.
display <- d$Category
display[d$Item.Code==263] <- "Other Oilseeds"
relabel <- c("Fiber crops"="Fibre crops","Palm Oil fruit"="Oil palm fruit",
             "Other Cereals"="Other cereals","Other Oilseeds"="Other oilseeds")
hit <- display %in% names(relabel)
display[hit] <- relabel[display[hit]]
which_group <- eligible[idx]
category <- grouped(loss[which_group,],list(country=label[idx][which_group],
  category=display[which_group]))
category <- rbind(category,data.frame(country="Africa",grouped(loss,list(category=display))))
grid <- expand.grid(country=c(g$country,"Africa"),category=unique(display),stringsAsFactors=FALSE)
category <- merge(grid,category,by=c("country","category"),all.x=TRUE)
category[is.na(category)] <- 0
emit(grouped(loss,list(iso_alpha3=d$iso_alpha3,category=display)),"ed4_categories")
for(nm in colnames(loss)) {
  v <- category[[nm]]
  category[[paste0(nm,"_pct")]] <- 100*ratio(v,ave(v,category$country,FUN=sum))
}
emit(category,"ed4_shares")
emit(data.frame(iso_alpha3=ids,area_ha=by_id(d$harvested_area_ha,d$iso_alpha3),
  fertilizer_loss_pct=100*s$farm/ct$Application_2023_ton,
  production_loss_pct=national$production_loss_pct),"si4_losses")
panels <- parfile("curve_panels")
series <- do.call(rbind,lapply(panels$curve_crop,function(name) {
  p <- curves[match(name,curves$Item),]
  n <- seq(0,p$n_max_kg_ha,length.out=301)
  response_N <- p$mitscherlich_a*(-expm1(-n*p$mitscherlich_k))
  sim <- outer(ns,response_N)+p$mitscherlich_y0*ys
  z <- t(apply(sim,2,quantile,c(.05,.5,.95)))
  data.frame(crop=name,kg_N_ha=n,unadjusted=p$mitscherlich_y0+response_N,
             low=z[,1],median=z[,2],high=z[,3])
}))
emit(series,"si3_curves")
headline <- c(countries=length(ids),links=nrow(edges),africa_bound=nrow(e),
  archived_backbone=nrow(archive),archived_retained_pct=100*sum(archive$N)/sum(old$N),
  updated_backbone=sum(e$backbone),affected=sum(eligible),
  direct_t=sum(s$direct),cascade_t=sum(s$cascade),retention_t=sum(s$retained),
  supply_gap_t=sum(s$gap),farm_loss_t=sum(s$farm),
  farm_loss_pct=100*sum(s$farm)/sum(ct$Application_2023_ton),
  total_loss,production_loss_pct=100*sum(national$tonnes)/sum(baseline[,1]),
  affected_loss_pct=100*sum(national$tonnes[eligible])/sum(baseline[eligible,1]),
  top5_share_pct=100*sum(head(sort(national$tonnes,decreasing=TRUE),5))/sum(national$tonnes),
  energy_person_years=sum(national$energy_person_years),protein_person_years=sum(national$protein_person_years),
  worker_years=sum(national$worker_years),restored_t=sum(restored),offset_pct=100*sum(restored)/sum(s$farm),
  cost_USD=sum(bill),USD_kg_N=sum(bill)/sum(restored)/1000,
  setNames(intervals$point[intervals$group=="All crops"],paste0(metrics,"_recovered_pct")),
  peak_net_USD=path$cumulative_net[peak],peak_offset_pct=path$mitigation_pct[peak],
  post_intervention_pct_optimum=tail(trajectory$post_intervention_pct,1))
emit(data.frame(indicator=names(headline),value=as.numeric(headline)),"summary")
