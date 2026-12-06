attributes(sleep)
t.test(sleep$extra[11:20], sleep$extra[1:10], paired = TRUE)
t.test(sleep$extra[11:20], sleep$extra[1:10], mu = 0.5, paired = TRUE, alternative = "greater")
sleep$group

oj <- ToothGrowth[ToothGrowth$supp == "OJ", ]
oj$dose <- factor(oj$dose)
summary(aov(len ~ dose, data = oj))