# Regression tests against independently archived research outputs.
# Called after the analysis. No reference file is read by a model module.
checks <- list()
check <- function(label,x,y,tolerance=0) {
  stopifnot(length(x)==length(y),length(x)>0,!anyNA(x),!anyNA(y))
  error <- if(is.numeric(x)) max(abs(x-y)) else sum(x!=y)
  checks[[label]] <<- data.frame(test=label,n=length(x),max_error=error,
                               tolerance=tolerance,pass=error<=tolerance)
}
check("Countries and crops",c(length(ids),nrow(d),length(unique(d$Item.Code)),sum(eligible),sum(major)),
      c(44,1914,137,34,16))
check("Network size",c(nrow(edges),length(unique(c(edges$from,edges$to))),nrow(e)),c(995,144,760))
base_ref <- lookup(ref("baseline"),ids)
check("N production t",ct$production_t,base_ref$production_t,1e-5)
check("N use t",ct$Application_2023_ton,base_ref$pre_t,.0001)
b <- ref("backbone_archive")
check("Backbone pairs",sort(paste(archive$from,archive$to)),sort(paste(b$exporter,b$importer)))
check("Backbone t",sort(archive$N),sort(b$N_trade_ton),1e-6)
check("Supplier ranking",scores$from,ref("suppliers")$exporter)
check("Supplier scores",scores$score,ref("suppliers")$critical_source_score,1e-9)
ex <- ref("exposure")
v <- lookup(exposure,ex$iso_alpha3)
check("HHI plotted",round(v$HHI,2),ex$hhi_import_sources,1e-9)
check("LSE plotted",v$LSE_as_plotted,ex$LSE,1e-6)
sr <- lookup(ref("shock"),ids)
check("Trade and farm t",unlist(s[c("farm","gap","direct","cascade","retained")]),
      unlist(sr[2:6]),1e-6)
single <- getcsv("ed2_single","output")
tags <- c(sprintf("S%02d_%s_%d",match(single$supplier,sources),single$supplier,as.integer(single$rate*100)),
          paste0("COMBINED_TOP10_",scenarios$rate*100))
sr <- ref("scenarios")
check("33 shock scenarios t",c(single$farm,scenarios$farm),
  sr$farm_application_loss_ton[match(paste(tags,c(single$iso_alpha3,scenarios$iso_alpha3)),
  paste(sr$scenario_id,sr$iso_alpha3))],1e-5)
check("External cascade Gg",sum(outside$cascade_N)/1000,84.134283,1e-6)
cr <- ref("crops")
cr <- cr[match(key(d),key(cr)),]
check("N rates kg/ha",d$rate,cr$baseline_N_rate_kg_ha,.0001)
check("Production losses t",d$lost_t,cr$production_loss_t,.001)
check("Food energy kcal",total_loss[2],13549.982100297884e9,1000)
check("Protein t",total_loss[3],338755.83265751816,.0001)
check("Lost USD",total_loss[4],7993311392.71914,1)
check("Worker years million",sum(national$worker_years)/1e6,4.67,.005)
check("Rotation USD/ha",as.matrix(budgets[3:5]),as.matrix(ref("rotation_budgets")[3:5]),1e-6)
rr <- ref("recovery")
check("Country recovery t",restored[rr$iso_alpha3],rr$selected_N_ton,.001)
check("Country cost USD",bill[rr$iso_alpha3],rr$incremental_cost_usd,2)
check("Dominant measure",tabulate(max.col(selected[eligible,],ties.method="first"),3),c(27,6,1))
check("MC offsets pct",cost_mc$mitigation_pct,ref("cost_draws")$mitigation_pct,1e-5)
check("MC USD/kg",cost_mc$usd_kg_N,ref("cost_draws")$unit_cost_usd_per_kg_N,1e-6)
ci_ref <- ref("intervals")
ci_ref <- ci_ref[match(paste(intervals$group,intervals$metric),paste(ci_ref$group,ci_ref$metric)),]
check("Recovery centres and bounds pct",as.matrix(intervals[c("point","lower","upper")]),
      as.matrix(ci_ref[3:5]),1e-5)
tr <- ref("trajectories")
check("Six countries kt",as.matrix(lookup(trajectory,tr$iso_alpha3)[c(3:5,7)])/1000,
      as.matrix(tr[c(2,4:6)]),1e-5)
check("Continental optimum bounds kt",opt_ci["AFR",]/1000,c(16611.4501004179,17496.1036543013,18733.5691093337),1e-5)
check("Post-intervention kt",tail(stages[,3],1)/1000,4149.54374506,1e-5)
p <- ref("pathway")
check("Pathway sequence",paste(path$iso_alpha3,path$intervention),paste(p$iso_alpha3,p$intervention))
check("Pathway steps t",path$N_t,p$selected_N_ton,.001)
check("Pathway net USD",path$cumulative_net,p$cumulative_net_benefit_usd,10)
check("Pathway peak step",peak,795)
loc <- lookup(ref("local"),local_summary$iso_alpha3)
check("Local first measure",local_summary$first,loc$first_intervention)
check("Local peak net USD",local_summary$peak_usd,loc$optimum_net_benefit_usd,10)
check("Local peak pct",local_summary$optimum_pct,loc$optimum_mitigation_pct,.0001)
budget <- lookup(ref("budget"),ids)
check("N budgets kt",as.matrix(getcsv("si5_budget","output")[c(2,4,3)]),as.matrix(budget[2:4]),1e-5)
check("Resource sensitivity Gg",as.vector(as.matrix(subset(sensitivity,iso_alpha3=="AFR")[c(3,5,4,6)]))/1000,
      ref("sensitivity")$replenished_N_Gg_N,1e-5)
gref <- lookup(ref("fig2d"),g$country,"country")
check("Fig 2d rates and equivalents",as.matrix(cbind(g$rate_pct,g$tonnes/1e6,g$energy_person_years/1e6,
  g$protein_person_years/1e6,g$worker_years/1e6)),as.matrix(gref[-1]),1e-6)
edref <- ref("ed4")
j <- match(paste(category$country,category$category),paste(edref$country,edref$crop))
check("ED4 country by crop shares",as.matrix(category[7:10]),as.matrix(edref[j,3:6]),1e-5)
check("Water m3",water$demand_m3,lookup(ref("water"),water$iso_alpha3)[,2],.002)
check("Response quantiles",as.matrix(series[seq(1,nrow(series),by=30),4:6]),
      as.matrix(ref("curves")[3:5]),1e-6)
report <- do.call(rbind,checks)
emit(report,"checks")
if(!all(report$pass)) {
  print(subset(report,!pass))
  stop("Regression check failed. See output/checks.csv")
}
message("PASS: ",nrow(report)," tests. See output/summary.csv and output/checks.csv")
