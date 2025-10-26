library(caret)
library(rgl)
library(FNN)


#Reading
setwd("~/Desktop/CourseDev/Unit 2/PresentationRScripts")
Adver<-read.csv("Advertising.csv",header=T)
attach(Adver)

#Quick visual
plot3d(TV,radio,sales)


#Quick fit of k=1 and k=30
predictors<-data.frame(TV=rep(0:300,51),radio=rep(0:50,each=301))
knn30<-knn.reg(Adver[,1:2],test=predictors,y=Adver$sales,k=30)
knn1<-knn.reg(Adver[,1:2],test=predictors,y=Adver$sales,k=1)

pred.surface<-matrix(knn30$pred,301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)

pred.surface<-matrix(knn1$pred,301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)


#K fold CV to choose the k

#Setting k fold parameters
fitControl<-trainControl(method="repeatedcv",number=10,repeats=1) 

#training the model via 10fold cv
knn.fit<-train(sales~TV+radio,
                  data=Adver,
                  method="knn",
                  trControl=fitControl
)

plot(knn.fit)
knn.fit

#Plot of KNN fit chosen from k-fold
preds<-predict(knn.fit,predictors)  #Predicting new observation to visualize
pred.surface<-matrix(preds,301,51)
plot3d(TV,radio,sales)
surface3d(0:300,0:50,pred.surface,alpha=.4)




#investigating more k
knn.fit2<-train(sales~TV+radio,
               data=Adver,
               method="knn",
               trControl=fitControl,
               tuneGrid=expand.grid(k=c(1:10,20,30))
)

knn.fit2
plot(knn.fit2)
