# Latest nonmissing observation. Price series additionally require positivity.
latest <- function(x,years,positive=FALSE) {
  value <- year <- rep(NA_real_,nrow(x))
  for(i in years) {
    z <- x[[paste0("Y",i)]]
    ok <- is.na(value) & is.finite(z) & (!positive | z>0)
    value[ok] <- z[ok]
    year[ok] <- i
  }
  data.frame(value,year)
}
mapping <- getcsv("mapping")
prices <- getcsv("producer_prices")
prices <- cbind(prices[1:2],latest(prices,2023:2019,TRUE))
prices <- subset(prices,is.finite(value))
clean_price <- function(v) {
  med <- median(v)
  spread <- mad(log(v))
  bounds <- med*c(1/20,20)
  if(length(v)>=5 && spread>0)
    bounds <- range(bounds,exp(median(log(v))+c(-3.5,3.5)*spread))
  v[v>bounds[2]] <- median(v[v>=bounds[1] & v<=bounds[2]])
  if(length(v)>=5) {
    q <- quantile(v,c(.025,.975))
    v <- pmin(pmax(v,q[1]),q[2])
  }
  v
}
prices$usd <- with(prices,ave(value,Item.Code,FUN=clean_price))
price_for <- function(code) {
  by_pair <- with(prices,tapply(usd,paste(iso_alpha3,Item.Code),median))
  z <- by_pair[paste(mapping$iso_alpha3,code)]
  item <- with(prices,tapply(usd,Item.Code,median))[as.character(code)]
  country <- with(prices,tapply(usd,iso_alpha3,median))[mapping$iso_alpha3]
  as.numeric(ifelse(is.finite(z),z,ifelse(is.finite(item),item,
    ifelse(is.finite(country),country,median(prices$usd)))))
}
mapping$producer_price_usd_t <- price_for(mapping$Item.Code)
mapping$soybean_proxy_price_usd_t <- price_for(rep(236,nrow(mapping)))
fbs <- getcsv("food_balance")
fbs$value <- latest(fbs,2023:2010)$value
fbs$Element <- match(fbs$Element,c("Food","Domestic supply quantity",
                                 "Food supply (kcal)","Protein supply quantity (t)"))
fbs <- fbs[!duplicated(fbs[1:3]),]
fwide <- reshape(fbs[c(1:3,ncol(fbs))],idvar=c("iso_alpha3","Item"),
                 timevar="Element",direction="wide")
food_ratios <- function(x) with(x,data.frame(
  food_use_share=pmin(1,pmax(0,value.1/value.2)),kcal_per_kg_food=value.3/value.1,
  protein_g_per_kg_food=value.4/value.1))
aggregated <- aggregate(fwide[paste0("value.",1:4)],list(Item=fwide$Item),
  function(z) if(all(is.na(z))) NA_real_ else sum(z,na.rm=TRUE))
nutrients <- function(items) {
  rows <- match(paste(mapping$iso_alpha3,items),paste(fwide$iso_alpha3,fwide$Item))
  country <- as.matrix(food_ratios(fwide)[rows,])
  region <- as.matrix(food_ratios(aggregated)[match(items,aggregated$Item),])
  bad <- !is.finite(country)
  country[bad] <- region[bad]
  country[!is.finite(country)] <- 0
  country
}
soyfood <- nutrients(rep("Soyabeans",nrow(mapping)))
colnames(soyfood) <- paste0("soybean_",colnames(soyfood))
mapping <- cbind(mapping,nutrients(mapping$fbs_item),soyfood)
