library(GGally)
library(ggplot2)
library(gridExtra)

setwd("~/Desktop/CourseDev/Unit 1/PresentationRScripts")
FEV<-read.csv("FEV.csv")
View(FEV)
FEV<-FEV[,-1]
names(FEV)

#Quick Visualization
ggpairs(FEV[,c(1,3,4,5,2)],mapping=ggplot2::aes(colour=Smoker),lower = list(continuous = wrap("points", alpha = 0.5,    size=0.5)))
boxplot(FEV~Smoker,data=FEV)


#Simple Pooled t-test
ttest<-lm(FEV~Smoker,data=FEV)
summary(ttest)

#If you don't believe me
Smokers<-FEV$FEV[which(FEV$Smoker=="Current")]
NonSmokers<-FEV$FEV[which(FEV$Smoker=="Non")]
t.test(NonSmokers,Smokers,var.equal=T)

#Acknowledging we have some confounding
p1<-ggplot(data=FEV,aes(x=Age,y=FEV,colour=Smoker))+geom_point()
p2<-ggplot(data=FEV,aes(x=Sex,y=FEV))+geom_boxplot()
grid.arrange(p1,p2,nrow=1)

plot(table(FEV$Sex,FEV$Smoker))

#If we want to adjust for Age and Sex
mymodel<-lm(FEV~Smoker+Age+Sex,data=FEV)
summary(mymodel)
confint(mymodel)
