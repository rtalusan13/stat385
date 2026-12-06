x_west <- state.center$x[state.region == "West"]
names(x_west) <- state.name[state.region == "West"]
y_west <- state.center$y[state.region == "West"]
names(y_west) <- state.name[state.region == "West"]
names_west <- state.name[state.region == "West"]

x_s <- state.center$x[state.region == "South"]
names(x_s) <- state.name[state.region == "South"]
y_s <- state.center$y[state.region == "South"]
names(y_s) <- state.name[state.region == "South"]
names_s <- state.name[state.region == "South"]

x_ne <- state.center$x[state.region == "Northeast"]
names(x_ne) <- state.name[state.region == "Northeast"]
y_ne <- state.center$y[state.region == "Northeast"]
names(y_ne) <- state.name[state.region == "Northeast"]
names_ne <- state.name[state.region == "Northeast"]
# illinois is north central, do not need to consider such

state.name[state.region == "West"]
state.name[state.region == "South"]
state.name[state.region == "Northeast"]
# candidates of penn, and one of wyoming, colorado, and new mexico
# most likely penn -> X -> colorado because center should be closest
# south candidates of oklahoma, arkansas, kentucky
# possible penn, texas, NM but i doubt it

dist_ne <- vector()
illinois_x <- state.center$x[state.name == "Illinois"]
illinois_y <- state.center$y[state.name == "Illinois"]
for(ii in 1:9){
  dist_ne[ii] <- ((illinois_x - x_ne[ii])^2 + (illinois_y - y_ne[ii])^2)^(1/2)
}
names_ne[which.min(dist_ne)]


penn_x <- state.center$x[state.name == "Pennsylvania"]
penn_y <- state.center$y[state.name == "Pennsylvania"]

dist_colorado <- vector()
colorado_x <- state.center$x[state.name == "Colorado"]
colorado_y <- state.center$y[state.name == "Colorado"]
for(ii in 1:16){
  dist_colorado[ii] <- (((penn_x - x_s[ii])^2 +(penn_y - y_s[ii])^2)^(1/2) + ((colorado_x - x_s[ii])^2 +(colorado_y - y_s[ii])^2)^(1/2))
}

dist_nm <- vector()
nm_x <- state.center$x[state.name == "New Mexico"]
nm_y <- state.center$y[state.name == "New Mexico"]
for(ii in 1:16){
  dist_nm[ii] <- (((penn_x - x_s[ii])^2 +(penn_y - y_s[ii])^2)^(1/2) + ((nm_x - x_s[ii])^2 +(nm_y - y_s[ii])^2)^(1/2))
}
names_s[which.min(dist_colorado)]
names_s[which.min(dist_nm)]
dist_colorado[which.min(dist_colorado)]
dist_nm[which.min(dist_nm)]

# penn -> kentucky -> colorado?
state.abb
