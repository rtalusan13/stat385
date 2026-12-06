vec <- c(5, 13, 28.9, 17)
mean(vec)

x <- 1:25
sum <- 0
for(i in x){
  sum <- sum + sqrt(i)
}
sum

stateVec <- state.area
median(stateVec)

stateNames <- state.name
stateNames
nameCounted <- nchar(stateNames)
nameCounted
mean(nameCounted)

nums <- 1:25
nums
divided <- (1646086081%%nums)
divided
check <- 1646086081/17
check
print(check*17)

n = 3239
for(ii in 1:99){
  if(n%%2){
    n = 3*n + 1
  } else {
    n = n/2
  }
}
n

