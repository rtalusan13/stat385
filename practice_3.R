# graph1
hp1 <- mtcars$hp
hp1
qsec1 <- mtcars$qsec
qsec1
#cyl1 <- table(mtcars$cyl)
#cyl1
# creates frequency table
cyl2 <- mtcars$cyl
cyl2
attributes(mtcars)
graph1 <- plot(hp1,qsec1, xlab = "Horsepower",
               ylab = "1/4 mile time (s)", pch = 17,
               col = (ifelse(cyl2 == 4,"black",
                             ifelse(cyl2 == 6,"red","green"))),
               main = "Association between HP and Speed")
grid(nx = NULL, ny = NULL,
     col="lightgray", lty = "solid",
     lwd = 1)
legend("topright", legend = c("4-cyl","6-cyl","8-cyl"),
       col = c("black","red","green"), pch = 17, lwd = 2)

hist(mtcars$mpg, ylab = "# of cars", xlab = "MPG",
     main = "Distribution of Fuel Efficiency")
abline(v = 25, col = "red", lwd = 3, lty = 2)

class(state.region)
temp <- as.integer(state.area)
q3 <- quantile(temp, 0.75, na.rm = TRUE)
upper_fence <- q3 + 1.5 *IQR(temp, na.rm = TRUE)
filtered <- subset(state.area, temp <= upper_fence)
for(ii in 1:length(filtered)){
  filtered[ii] <- filtered[ii]/100000
}
regions <- subset(state.region, temp <= upper_fence)
boxplot(filtered ~ regions,
        main = "State Areas (excluding large outliers)",
        xlab = "Regions", ylab = "Area in 100,000 sqm",
        ylim = c(0, 2.5), col = c("red", "blue", "red", "blue"))



oil <- Seatbelts[,"PetrolPrice"][49:73]
oil
plot(oil, type='l', xlab = "Months After Jan. 1973",
     ylab = "Price of Petrol per Liter",
     main = "Petrol Prices from Jan. 1973 - Jan 1975")
attributes(Seatbelts[,"PetrolPrice"])
Seatbelts[,"PetrolPrice"]
# jan 1973 - jan 1975

law <- Seatbelts[,"law"]
dk <- Seatbelts[,"DriversKilled"]
hist(dk, xlab = "Months, Starting in 1969",
     ylab = "Drivers Killed",
     main = "Drivers Killed Before and After the 1983 Seatbelt Law",
     col = "white",
     breaks = 60)
abline(v = (1983-1969)*12, col = "red", lwd = 3, lty = 2)