library(ISLR) #Auto data set lives here
library(GGally) ##ggpairs

View(Auto)

#Cleaning up the cylinder variable
index<-which(Auto$cylinders %in% c(3,5))  #which rows are 3 and 5 cylinders
Auto.reduced<-Auto[-index,]  #deleting rows with 3 and 5 cylinders
Auto.reduced$cylinders<-factor(Auto.reduced$cylinders)
Auto.reduced$origin<-factor(Auto.reduced$origin)
names(Auto.reduced)

ggpairs(Auto.reduced[,c(2,4,1)],mapping=ggplot2::aes(colour=cylinders),legend=3,
        lower = list(continuous = wrap("points", alpha = 0.5,    size=0.5)))


#Determining transformations from residuals
simple.mlr<-lm(mpg~horsepower,data=Auto.reduced)
par(mfrow=c(2,2))
plot(simple.mlr)
par(mfrow=c(1,1))


#Plotting residual versus the predictor
plot(Auto.reduced$horsepower,simple.mlr$residuals)


#Example of fixing trend in residual plot
poly.mlr<-lm(mpg~poly(horsepower,2,raw=T),data=Auto.reduced)
par(mfrow=c(2,2))
plot(poly.mlr)


#transforming response for constant variance fix
log.poly.mlr<-lm(log(mpg)~poly(horsepower,2,raw=T),data=Auto.reduced)
plot(log.poly.mlr)
par(mfrow=c(1,1))


#Sanity check.  Lets check EDA to make sure what we are doing makes sense.
par(mfrow=c(1,2))
plot(log(mpg)~horsepower,data=Auto.reduced)
plot(mpg~horsepower,data=Auto.reduced)
par(mfrow=c(1,1))






#Contrasts Example
Auto.reduced$logMPG<-log(Auto.reduced$mpg)
names(Auto.reduced)
ggpairs(Auto.reduced[,c(2,4,10)],mapping=ggplot2::aes(colour=cylinders),legend=3,
        lower = list(continuous = wrap("points", alpha = 0.5,    size=0.5)))



mymodel<-lm(log(mpg)~cylinders+horsepower+cylinders:horsepower,data=Auto.reduced)
par(mfrow=c(2,2))
plot(mymodel)
par(mfrow=c(1,1))

# F test for each group of predictors 
library(car)
Anova(mymodel,type=3)

#Individual coefficients
summary(mymodel)



#Plot the individual line fits
ggplot(data=Auto.reduced, aes(x=horsepower, 
           y=logMPG, 
           color=cylinders))+
  geom_point()+
  geom_smooth(method="lm")


#Contrast function for students
lm.contrast<-function(lmobj,contrast){
  if(is.matrix(contrast)==F) contrast<-matrix(contrast,nrow=1)
  if(ncol(contrast)!=length(coef(lmobj))) return("Error: Contrast length does not match the number of coefficients in linear model object.")
  estimates<-contrast %*% coef(lmobj)
  se<- sqrt(diag(contrast %*% vcov(lmobj) %*% t(contrast)))
  t.stat<-estimates/se
  p.val<-pt(-abs(t.stat),df=lmobj$df.residual)
  ci.l<-estimates-qt(.975,df=lmobj$df.residual)*se
  ci.u<-estimates+qt(.975,df=lmobj$df.residual)*se
  results<-data.frame(Estimates=estimates,SE=se,t.stat,p.val,Lower=ci.l,Upper=ci.u)
  return(results)
  }

#Reference for Contrasts
summary(mymodel)

#Individual contrasts
slope.4<-c(0,0,0,1,0,0)
slope.6<-c(0,0,0,1,1,0)
slope.8<-c(0,0,0,1,0,1)


lm.contrast(mymodel,slope.4)
lm.contrast(mymodel,slope.6)
lm.contrast(mymodel,slope.8)

#Note we could have put the two contrast in one matrix
slope.matrix<-rbind(slope.4,slope.6,slope.8)
slope.matrix
lm.contrast(mymodel,slope.matrix)






