#install.packages(ggplot2)
library(ggplot2)
mw <- data.frame(midwest)
attributes(mw)
ggplot(mw, aes(x = percollege, y = percbelowpoverty)) +
  geom_point()

remove <- which(mw$percollege > 35 & mw$percbelowpoverty > 25)
mw$PID[remove]
mwr <- mw[-remove,]

cor(mwr$percbelowpoverty[mwr$state == "IL"], mwr$percollege[mwr$state == "IL"])

null_dist <- replicate(100000,  cor(mwr$percbelowpoverty[mwr$state == "IL"], sample(mwr$percollege[mwr$state == "IL"])))
quantile(null_dist, 0.05)

metro <- as.logical(mwr$inmetro[mwr$state == "IL"])
for(ii in 1:100000){
  shuffle <- (mwr$percollege[mwr$state == "IL"])
  shuffle[metro] <- sample(mwr$percollege[mwr$state == "IL"][metro])
  shuffle[!metro] <- sample(mwr$percollege[mwr$state == "IL"][!metro])
  null_dist[ii] <- cor(mwr$percbelowpoverty[mwr$state == "IL"], shuffle)
}

median(null_dist)
quantile(null_dist, 0.05)

q6 <- mw[mw$state == "IL" | mw$state == "IN",]
metro1 <- as.logical(q6$inmetro)

null_dist1 <- rep(NA, 100000)
for(ii in 1:100000){
  bears <- q6$state # chicago & indiana bears !!
  bears[metro1] <- sample(q6$state[metro1])
  bears[!metro1] <- sample(q6$state[!metro1])
  null_dist1[ii] <- mean(q6$percollege[bears == "IL"]) - mean(q6$percollege[bears == "IN"])
}
median(null_dist1)