# Shared crop-level draws. Sum countries before computing continental quantiles.
ha <- getcsv("optimum_area")
opt <- parfile("optimum")
uniform <- parfile("optimum_u")
stopifnot(all(ha$Item.Code %in% opt$Item_Code),nrow(uniform)==draws)
rate_draws <- sapply(seq_len(nrow(opt)),function(i) {
  bounds <- unlist(opt[i,c(4,3,5)])
  if(anyNA(bounds)||bounds[1]==bounds[3]) return(rep(bounds[2],draws))
  tri(uniform[[paste0("X",opt$Item_Code[i])]],bounds)
})
area_matrix <- xtabs(Area_ha_2023~iso_alpha3+Item.Code,ha)[ids,]
opt_mc <- as.matrix(area_matrix) %*% t(rate_draws[,match(colnames(area_matrix),opt$Item_Code)])
det_t <- by_id(ha$Area_ha_2023*ha$Optimal_N_application_rate,ha$iso_alpha3)/1000
pre <- ct$Application_2023_ton
extra <- pmin(pmax(0,det_t-pre),pmax(0,rowSums(potential)-restored))
stages <- cbind(pre,post_shock=pre-s$farm,post_intervention=pre-s$farm+restored+extra)
all_rows <- function(x) rbind(x,AFR=colSums(x))
stages <- all_rows(stages)
areas <- rowSums(all_rows(area_matrix))
opt_ci <- t(apply(all_rows(opt_mc)/1000,1,ci))
trajectory <- data.frame(iso_alpha3=c(ids,"AFR"),area_ha=areas,stages,
  optimum_low_t=opt_ci[,1],optimum_t=opt_ci[,2],optimum_high_t=opt_ci[,3],
  setNames(as.data.frame(100*stages/opt_ci[,2]),paste0(colnames(stages),"_pct")),
  setNames(as.data.frame(1000*stages/areas),paste0(colnames(stages),"_kg_ha")))
emit(trajectory,"fig4_ed5_sufficiency")
intensity <- c(0,.25,.50,.75,1,1.5,2)
sensitivity <- do.call(rbind,lapply(intensity,function(z) {
  values <- cbind(potential,combined=rowSums(potential))*z
  data.frame(iso_alpha3=c(ids,"AFR"),intensity=z,all_rows(pmin(values,s$farm)))
}))
emit(sensitivity,"si8_resource_sensitivity_t")
