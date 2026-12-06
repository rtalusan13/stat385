library(ggplot2)
ec<-as.data.frame(economics)
ec$Year <- as.numeric(format(as.Date(ec$date),"%Y"))
base_font <- 20

#attributes(ec)
ec$PECP <- ec$pce/ec$pop
years <- 1969:2015
avg <- rep(NA, length(years))
for(ii in 1:length(years)){
  avg[ii] <- mean(ec$PECP[ec$Year == years[ii]])
}
#avg ; checking if 1970 is right
yearly <- data.frame(Year = years, pecp = avg)
yearly$Change <- c(NA, diff(yearly$pecp) / head(yearly$pecp, -1))
yearly <- yearly[yearly$Year >= 1970,]
yearly$Decade <- factor(yearly$Year - (yearly$Year%%10))

ggplot(yearly, aes(x = Year, y = Change)) +
  geom_point(aes(color = Decade), size = 3) +
  theme_bw(base_size = base_font) +
  labs(title = "Decrease in year-to-year % change", y = "% change: PCE/capita") +
  theme(panel.grid = element_blank(), panel.border = element_blank(), axis.line = element_line(color = "black")) +
  geom_segment(x = 1970, xend = 2015, y = 0, yend = 0) + 
  geom_smooth(method = "lm" , formula = y ~ x, se = TRUE, linewidth = 0.8)