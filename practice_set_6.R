library(nycflights13)
library(dplyr)
names(flights)
head(flights)
dim(flights)

flights_in <- flights[(flights$origin %in% airports$faa) & (flights$dest %in% airports$faa),]
dim(flights_in)

join_FA <- left_join(flights_in, airports,  by=c("origin"="faa"))
mean_longitude <- mean(join_FA$lon)
mean_longitude

q3 <- airports[, c("faa", "lon", "lat")]
find_max_origin <- left_join(flights_in, q3, by=c("origin"="faa"))
find_max_origin <- rename(find_max_origin, origin_lon = lon, origin_lat = lat)
find_max_dest <- left_join(find_max_origin, q3, by=c("dest"="faa"))
find_max_dest <- rename(find_max_dest, dest_lon = lon, dest_lat = lat)
max(find_max_dest$dest_lat)

lon_changes <- transform(find_max_dest, change_lon = dest_lon - origin_lon, change_lat = dest_lat - origin_lat)
#lon_changes <- transform(find_max_dest, change_lon = dest_lon - origin_lon)
sd(lon_changes$change_lon)

#southwest carrior code = WN, fidn # of lfights
sw <- lon_changes[lon_changes$carrier == "WN",]
dim(sw) # 12275 24

#lat_changes <- transform(find_max_dest, change_lat = dest_lat - origin_lat)
100 * mean(sw$change_lat < 0)