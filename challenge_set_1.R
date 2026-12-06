y <- as.numeric(lynx)
x <- as.numeric(USAccDeaths)
mostNegativeCorr <- 1
for(ii in 1:(length(x)-24)){
  for(jj in 1:(length(y)-24)){
    corr <- cor(x[ii:(ii+24)],y[jj:(jj+24)])
    if(corr < mostNegativeCorr) mostNegativeCorr <- corr
    }
}
mostNegativeCorr

