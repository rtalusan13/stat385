#install.packages("tidyverse")
# run in console
library(ggplot2)
#ggplot(mtcars, aes*wt, mog, size = .5))+
#  geom_point() +
#  geom_smooth + etc..
ggplot(mtcars, aes(x=wt, y=mpg, size=.5, color = factor(cyl)))+
  geom_point()+
  geom_smooth(method="lm")
# method="lm", method="loess"
# method="gam", formula(x) = y ~ s(x)