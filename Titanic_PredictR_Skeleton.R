#install.packages("titanic")
library(titanic)
library(ggplot2)
data("titanic_train")

## I split the "train" data here
## back up into train/test because
## the "test" set doesn't have outcomes
dbt<-titanic_train
dbt$Survived<-factor(dbt$Survived)

## Take every other one for training
trainInd<-seq(2,dim(dbt)[1],by=2)
trainDF<-dbt[trainInd,]
## What should be the index of my testing data?
testDF<-dbt[-trainInd,]


# First plot, correlating survival with age
model <- glm(Survived ~ Age,
             data = trainDF, family = binomial)

trainDF[,"pred"]<-predict(model, trainDF, type = "response")
ggplot(trainDF, aes(x = Age, fill = Survived))+
  geom_density(alpha = 0.5)

# Second plot, adding new factors
#model_new <- glm(Survived ~ Pclass,
#             data = trainDF, family = binomial)
#trainDF[,"pred"]<-predict(model_new, trainDF, type = "response")
#ggplot(trainDF, aes(x = Pclass, fill = Survived))+
#  geom_density(alpha = 0.5)