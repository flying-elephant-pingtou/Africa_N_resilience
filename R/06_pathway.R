# The next increment competes on favourable / adverse marginal economic flows.
# Country states are independent. Only the country just selected needs refreshing.
pathway <- function() {
  state <- potential*0
  opts <- which(potential>0,arr.ind=TRUE)
  opts <- opts[order(ids[opts[,1]],opts[,2]),,drop=FALSE]
  account <- function(i,v) {
    j <- rows[[ids[i]]]
    ef <- response(d[j,],v)
    displaced <- sum(ef[,2]*d$producer_price_usd_t[j])
    c(sum(ef[,1]*d$producer_price_usd_t[j]),-displaced,
      sum(ef[,3]*d$soybean_proxy_price_usd_t[j]),displaced*following_gain[2])
  }
  candidates <- matrix(0,nrow(opts),7,dimnames=list(NULL,
      c("N_t","cost","crop_value","net","favourable","adverse","bcr")))
  refresh <- function(i) {
    v <- state[i,]
    prev <- account(i,v)
    for(k in which(opts[,1]==i)) {
      j <- opts[k,2]
      delta <- min(potential[i,j]/chunks,potential[i,j]-v[j],s$farm[i]-sum(v))
      if(delta<=1e-8) {
        candidates[k,"N_t"] <<- 0
        next
      }
      new <- v
      new[j] <- new[j]+delta
      flows <- c(account(i,new)-prev,-cost[i,j]*delta)
      pos <- sum(pmax(0,flows))
      neg <- sum(pmax(0,-flows))
      bcr <- if(neg>1e-8) pos/neg else if(pos>1e-8) Inf else 1
      candidates[k,] <<- c(delta,-flows[5],sum(flows[1:4]),sum(flows),pos,neg,bcr)
    }
  }
  for(i in which(eligible)) refresh(i)
  records <- list()
  while(any(candidates[,1]>0)) {
    live <- which(candidates[,1]>0)
    k <- live[order(-candidates[live,"bcr"],-candidates[live,"net"],live)[1]]
    i <- opts[k,1]
    j <- opts[k,2]
    state[i,j] <- state[i,j]+candidates[k,1]
    records[[length(records)+1]] <- c(country=i,method=j,candidates[k,])
    refresh(i)
  }
  path <- as.data.frame(do.call(rbind,records))
  path$iso_alpha3 <- ids[path$country]
  path$intervention <- methods_N[path$method]
  path$country <- path$method <- NULL
  path$step <- seq_len(nrow(path))
  path$cumulative_net <- cumsum(path$net)
  path$cumulative_cost <- cumsum(path$cost)
  path$mitigation_pct <- 100*cumsum(path$N_t)/sum(s$farm)
  path$local_net <- ave(path$net,path$iso_alpha3,FUN=cumsum)
  path$local_mitigation_pct <- 100*ave(path$N_t,path$iso_alpha3,FUN=cumsum)/
    s$farm[match(path$iso_alpha3,ids)]
  stopifnot(max(abs(rowSums(state)-restored))<1e-5)
  path
}
path <- pathway()
peak <- which.max(path$cumulative_net)
emit(path,"si6_pathway")
emit(path[c(peak,nrow(path)),],"si6_peak_and_full")
local_summary <- do.call(rbind,lapply(split(path,path$iso_alpha3),function(x) {
  i <- which.max(c(0,x$local_net))-1
  data.frame(iso_alpha3=x$iso_alpha3[1],first=x$intervention[1],
    peak_step=i,steps=nrow(x),optimum_pct=c(0,x$local_mitigation_pct)[i+1],
    full_pct=tail(x$local_mitigation_pct,1),peak_usd=c(0,x$local_net)[i+1])
}))
emit(local_summary,"si6_local")
