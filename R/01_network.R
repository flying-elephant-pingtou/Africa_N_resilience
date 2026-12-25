ct <- getcsv("countries")
ids <- ct$iso_alpha3
stopifnot(!anyDuplicated(ids), length(ids)==44L)
fert <- lookup(getcsv("fao_fertilizer"),ids)
clim <- lookup(getcsv("climate"),ids)
targets <- fert$rate_N_kg_ha*clim$cropland_1000ha*1000
ct$Application_2023_ton <- targets/1000
ct$production_t <- ifelse(is.na(fert$production_2023_t),0,fert$production_2023_t)
prev <- ids %in% c("ZAF","ZWE")
ct$production_t[prev] <- fert$production_2022_t[prev]
cal <- parfile("production_calibration")
ct$production_t[match(cal$iso_alpha3,ids)] <- cal$production_t
raw <- getcsv("trade")
hs <- parfile("fertilizers")
mass <- with(raw, ifelse(!is.na(netWgt) & netWgt>0,netWgt/1000,
  ifelse(qtyUnitAbbr=="kg",qty/1000,ifelse(qtyUnitAbbr=="t",qty,NA))))
raw$N <- mass * lookup(hs,raw$cmdCode,"hs6")$N_fraction
edges <- aggregate(N ~ partnerISO + reporterISO,
  subset(raw,N>0 & partnerISO!=reporterISO), sum)
names(edges) <- c("from","to","N")
e <- subset(edges,to %in% ids)
e <- e[order(-e$N),]
alpha <- function(f, node) {
  k <- ave(f,node,FUN=length)
  ifelse(k<=1,1,(1-f/ave(f,node,FUN=sum))^(k-1))
}
e$share <- e$N / ave(e$N,e$to,FUN=sum)
e$backbone <- with(e,share>=.20 | cumsum(N)/sum(N)<=.80 |
  pmin(alpha(N,from),alpha(N,to))<=.05)
# The historical backbone required a physical quantity unit. Shocks
# prioritise net weight, also retaining records without a quantity unit.
reported <- with(raw,ifelse(qtyUnitAbbr %in% c("kg","t"),netWgt/1000,NA))
raw$reported_N <- reported*lookup(hs,raw$cmdCode,"hs6")$N_fraction
old <- aggregate(reported_N~partnerISO+reporterISO,subset(raw,reported_N>0 &
  partnerISO!=reporterISO & reporterISO %in% ids),sum)
names(old) <- c("from","to","N")
old <- old[order(-old$N),]
old$share <- old$N/ave(old$N,old$to,FUN=sum)
old$backbone <- with(old,share>=.20 | cumsum(N)/sum(N)<=.80 |
  pmin(alpha(N,from),alpha(N,to))<=.05)
archive <- subset(old,backbone)
e$published <- paste(e$from,e$to) %in% paste(archive$from,archive$to)
emit(archive,"fig1_backbone")
emit(edges,"fig1_all_links")
emit(e,"fig1_edges")
emit(subset(e,backbone!=published),"backbone_audit")
by_id <- function(x, group, keys=ids) {
  stopifnot(length(x)==length(group),!anyNA(x))
  v <- as.numeric(tapply(x,group,sum)[keys])
  replace(v,is.na(v),0)
}
imports <- function(x) by_id(x,e$to)
# The archived balance included self-reports and retained ten significant digits.
j <- which(raw$reported_N>0)
ct$total_import_N <- signif(by_id(raw$reported_N[j],raw$reporterISO[j]),10)
ct$total_export_N <- signif(by_id(raw$reported_N[j],raw$partnerISO[j]),10)
emit(ct,"baseline")
gross <- ct$production_t + ct$total_import_N
exposure <- data.frame(iso_alpha3=ids,import_dependence=ratio(ct$total_import_N,gross),
  HHI=imports(e$share^2), largest_supplier_share=as.numeric(tapply(e$share,e$to,max)[ids]))
exposure$HHI[is.na(exposure$largest_supplier_share)] <- NA
exposure$LSE <- exposure$import_dependence * exposure$largest_supplier_share
# Keep both definitions so the impact of domestic self-reports is visible.
all_flows <- aggregate(N~partnerISO+reporterISO,subset(raw,N>0 & reporterISO %in% ids),sum)
shares <- with(all_flows,N/ave(N,reporterISO,FUN=sum))
exposure$LSE_as_plotted <- exposure$import_dependence*
  as.numeric(tapply(shares,all_flows$reporterISO,max)[ids])
emit(exposure,"fig1_exposure")
emit(data.frame(iso_alpha3=ids,balance_import_t=ct$total_import_N,
  network_import_t=imports(e$N),balance_export_t=ct$total_export_N,
  network_export_t=by_id(edges$N,edges$from)),"balance_audit")
scores <- aggregate(cbind(flow=N,reach=rep(1,nrow(e)),backbone=N*backbone,
                         concentrated=N*share)~from,e,sum)
scale01 <- function(x) (x-min(x))/diff(range(x))
scores$backbone_rebuilt <- scores$backbone
scores$backbone <- by_id(archive$N,archive$from,scores$from)
scores$score_rebuilt <- as.vector(sapply(log1p(scores[c("flow","reach","backbone_rebuilt","concentrated")]),scale01) %*% score_weights)
scores$score <- as.vector(sapply(log1p(scores[names(score_weights)]),scale01) %*% score_weights)
scores <- scores[order(-scores$score,-scores$flow),]
sources <- head(scores$from,n_suppliers)
emit(scores,"si1_suppliers")
# Retention applies to remaining exports. External destinations receive only one spillover.
shock <- function(rate, src=sources) {
  base <- imports(e$N)
  cap <- 1-rate*(ids %in% src)
  exports <- ct$total_export_N
  direct <- e$N * (1-rate*(e$from %in% src))
  flow <- direct
  for (iter in seq_len(max_iterations)) {
    shortage <- pmax(0,base-imports(flow))
    retained <- pmin(exports*cap,shortage)
    factor_out <- cap-ifelse(exports>0,retained/exports,0)
    idx <- match(e$from,ids)
    updated <- ifelse(is.na(idx),direct,e$N*factor_out[idx])
    delta <- max(abs(updated-flow))
    flow <- updated
    if (delta<=tol) break
  }
  stopifnot(delta<=tol)
  loss <- pmax(0,base-imports(flow))
  initial <- pmax(0,base-imports(direct))
  gap <- pmax(0,pmin(loss,ct$total_import_N)-retained-pmax(0,exports*(1-cap)-ct$production_t))
  data.frame(iso_alpha3=ids,rate,iterations=iter,direct=initial,cascade=pmax(0,loss-initial),
    retained,gap,farm=pmin(ct$Application_2023_ton,gap))
}
scenarios <- do.call(rbind,lapply(rates,shock))
emit(scenarios,"ed2_combined")
emit(do.call(rbind,lapply(sources,function(i)
  cbind(supplier=i,do.call(rbind,lapply(rates,shock,src=i))))),"ed2_single")
s <- shock(.50)
emit(s,"fig2_shock")
outside <- subset(edges,from %in% ids & !to %in% ids)
outside$cascade_N <- outside$N * (s$retained/ct$total_export_N)[match(outside$from,ids)]
emit(aggregate(cascade_N~to,subset(outside,cascade_N>0),sum),"si2_external")
