library(ggplot2)
library(GGally)
library(rgl) ##For mac users you may need to download Xquartz before the 3d plots will run.
library(tree)
library(ISLR)
library(randomForest)
library(FNN)


#Read in data set
setwd("~/Desktop")
Adver<-read.csv("Advertising.csv",header=T)
Adver<-Adver[,-1]
View(Adver)


#Lets make a pretty plot for the predictor space along with the response
#Top down view
ggpairs(Adver)
p1<-ggplot(Adver,aes(x=radio,y=TV,fill=sales))
p1+geom_point(aes(color=sales))
p1+geom_point(shape=21,size=2.5)+scale_fill_gradient(low='white', high='blue')


#plotting regression fit of sales 
#illustrating predictor space
simple.fit<-lm(sales~TV+radio,data=Adver)
attach(Adver)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,outer(0:300,0:50,function(x,y) {2.92+.04575*x+.18799*y}),alpha=.4)


#plotting regression fit with a little more complexity
complex.fit<-lm(sales~TV+radio+TV:radio,data=Adver)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,outer(0:300,0:50,function(x,y) {6.75+.019*x+.0288*y+.0011*x*y}),alpha=.4)



#Nonparametric example
#Regression Tree Example #1
short.tree<-tree(sales~TV+radio,Adver,mincut=50)
predictors<-data.frame(TV=rep(0:300,51),radio=rep(0:50,each=301))
pred.surface<-matrix(predict(short.tree,newdata=predictors),301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)

#Regression Tree Example #2
deeper.tree<-tree(sales~TV+radio,Adver)
pred.surface<-matrix(predict(deeper.tree,newdata=predictors),301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)

#KNN Regression  5 Neighbors
knn5<-knn.reg(Adver[,1:2],test=predictors,y=Adver$sales,k=5)
pred.surface<-matrix(knn5$pred,301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)

#KNN Regression  15 Neighbors
knn5<-knn.reg(Adver[,1:2],test=predictors,y=Adver$sales,k=25)
pred.surface<-matrix(knn5$pred,301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)

