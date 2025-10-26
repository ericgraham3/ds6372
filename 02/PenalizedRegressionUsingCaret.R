library(caret)
library(ISLR)


View(Auto)
names(Auto)
newAuto<-Auto
newAuto$cylinders=as.factor(newAuto$cylinders)
newAuto$origin=as.factor(newAuto$origin)


#Setting kfold parameters
fitControl<-trainControl(method="repeatedcv",number=5,repeats=1) 


#Fitting glmnet
set.seed(1234)
glmnet.fit<-train(log(mpg)~cylinders+displacement+horsepower+weight+acceleration+year+origin,
                  data=newAuto,
                  method="glmnet",
                  trControl=fitControl
)

glmnet.fit
plot(glmnet.fit)


#Investigating coefficients
opt.pen<-glmnet.fit$finalModel$lambdaOpt #penalty term
coef(glmnet.fit$finalModel,opt.pen)


summary(lm(log(mpg)~cylinders+displacement+horsepower+weight+acceleration+year+origin,
           data=newAuto))







#Lets force a LASSO model and add complexity
set.seed(1234)
glmnet.fit2<-train(log(mpg)~cylinders+displacement+horsepower+poly(weight,3)+poly(acceleration,3)+year+origin+
                     cylinders:horsepower+poly(weight,3),
                  data=newAuto,
                  method="glmnet",
                  trControl=fitControl,
                  tuneGrid=expand.grid(data.frame(alpha=1,lambda=seq(0,.05,.001)))
)

glmnet.fit2
plot(glmnet.fit2)

opt.pen<-glmnet.fit2$finalModel$lambdaOpt   #penalty term
coef(glmnet.fit2$finalModel,opt.pen)
