
library(ggplot2)

setwd("~/Desktop/CourseDev/Unit 13/PresentationRScripts")
golf<-read.csv("GolfData2.csv",stringsAsFactors = T)
View(golf)
names(golf)

#Performing PCA on predictors
golf.x<-golf[,-c(1,8,10,11,12:31)]
names(golf.x)

pca.result<-prcomp(golf.x, scale.=T)

#Eignenvector Matrix
View(pca.result$rotation)   #phi in Slides

#Eigen Values
eigenvals<-(pca.result$sdev)^2    #lambda's in Slides
plot(eigenvals)


#Scree plots
par(mfrow=c(1,2))
plot(eigenvals,type="l",main="Scree Plot PC's",ylab="Eigen Values (variance)",xlab="PC")
plot(eigenvals/sum(eigenvals),type="l",main="Scree Plot PC's",ylab="Prop. Var. Explained",ylim=c(0,1),xlab="PC")
cumulative.prop<-cumsum(eigenvals/sum(eigenvals))
lines(cumulative.prop,lty=2)
legend("topleft", legend=c("Prop","Cumulative"),
       lty=1:2, cex=0.8)

data.frame(PC=1:length(eigenvals),Prop=eigenvals/sum(eigenvals),Cumulative=cumulative.prop)

#Suppose we reduce down to 4 variables
newgolf<-data.frame(pca.result$x[,1:4])
newgolf$AvgWinnings<-golf$AvgWinnings
View(newgolf)

ggplot(newgolf,aes(x=PC1,y=log(AvgWinnings)))+geom_point()+geom_smooth()
ggplot(newgolf,aes(x=PC2,y=log(AvgWinnings)))+geom_point()+geom_smooth()
ggplot(newgolf,aes(x=PC3,y=log(AvgWinnings)))+geom_point()+geom_smooth()
ggplot(newgolf,aes(x=PC4,y=log(AvgWinnings)))+geom_point()+geom_smooth()

#Quick show of correlation matrix of new variables
cor(newgolf)

#Interesting observation
#Note the high loadings on PC2 and PC3
pca.result$rotation



#Suppose we want to take the 4 PCS and convert just these 4 to the original data set
#Function here always assumes you are scaling variables
pc.approx<-function(pcres,num){
  n<-nrow(pcres$x)
  #X.approx<-(pcres$x[,1:num]%*%t(pcres$rotation[,1:num])+rep(pcres$center,each=n))/rep(pcres$scale,each=n)
  X.approx<-rep(pcres$scale,each=n)*(pcres$x[,1:num]%*%t(pcres$rotation[,1:num]))+rep(pcres$center,each=n)
  names(X.approx)<-names(pcres$center)
  X.approx
}


par(mfrow=c(2,2))
golf.approx<-pc.approx(pca.result,2)
View(golf.approx)
plot(golf.x[,1],golf.approx[,1],main="2PCs",xlab="Age",ylab="Approx Age")
cor(golf.x[,1],golf.approx[,1])


golf.approx<-pc.approx(pca.result,4)
plot(golf.x[,1],golf.approx[,1],main="4PCs",xlab="Age",ylab="Approx Age")
cor(golf.x[,1],golf.approx[,1])

golf.approx<-pc.approx(pca.result,6)
plot(golf.x[,1],golf.approx[,1],main="6PCs",xlab="Age",ylab="Approx Age")
cor(golf.x[,1],golf.approx[,1])

golf.approx<-pc.approx(pca.result,7)
plot(golf.x[,1],golf.approx[,1],main="7PCs",xlab="Age",ylab="Approx Age")
cor(golf.x[,1],golf.approx[,1])

































#########################################
#Image compression example

install.packages("magick")
install.packages("rsvg")
library(jpeg)
library(magick)


luna<-image_read('Luna.jpg')
print(luna)

photo<-readJPEG("Luna.jpg")

#note there are 3 matrices for (RGB)
#We will perform PCA on each
dim(photo)

pcaR<-prcomp(photo[,,1],center=F)
pcaG<-prcomp(photo[,,2],center=F)
pcaB<-prcomp(photo[,,3],center=F)

pcaRGB<-list(pcaR,pcaG,pcaB)


#Reconstruct Image using 3,25,50 PCs
index<-c(3,25,50,100,200)
for(i in 1:length(index)){
  compImage<-sapply(pcaRGB,function(j){
    compressed<-j$x[,1:index[i]] %*% t(j$rotation[,1:index[i]])
  },simplify='array')
  writeJPEG(compImage,paste('Luna_PC',index[i],'.jpg',sep=""))
}


luna25<-image_read('luna_PC25.jpg')
print(luna25)

luna200<-image_read('luna_PC200.jpg')
print(luna200)

#




#install.packages("magick")
#install.packages("rsvg")
#library(magick)
#tiger <- image_read_svg('http://jeroen.github.io/images/tiger.svg', width = 350)
#print(tiger)

#image_write(frink, path = "tiger.jpg", format = "jpeg", quality = 75)