# Annual inflation (%) and 2023 currency units per USD, from WDI.
zm <- c(1,cumprod(1+c(6.97767605,7.80687554,10.11059289,17.86973008,
  6.57731154,7.49457193,9.15031644,15.73306047,22.02076762,10.99320392,10.88453169)/100))
zambia <- tail(zm,1)/median(zm[c(1,3)])/20.212017866195
malawi <- 720*prod(1+c(12.42017811,9.37083606,8.62551470,9.33014411,
  20.95396973,28.78974282)/100)/1161.094366666670
# Budget differences are alternative crop variable costs minus cereal costs.
# The unmatched case is a shared symmetric proxy of +/-1 USD/kg at 26 kg N/ha.
budgets <- data.frame(country_iso3=c("unmatched","ZMB","MWI","MWI","ZAF","ZWE"),
  replaced_crop=c("unmatched","Maize (corn)","Maize (corn)","Rice","Maize (corn)","Maize (corn)"),
  rbind(c(-26,0,26),(c(900,1380,1380)-2143)*zambia,
    c(174-199,-14.5,125-129)*malawi,c(174-227,-43.5,125-159)*malawi,
    rep((13357.86-18349.27)/18.450244178500,3),rep(300-230,3)))
names(budgets)[3:5] <- c("lower_usd_per_ha","central_usd_per_ha","upper_usd_per_ha")
emit(budgets,"rotation_budgets")
