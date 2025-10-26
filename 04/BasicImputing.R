library(caret)   #for prediction models and k-fold CV
library(naniar)  #for graphing missing data behavior
#library(RANN)


setwd("~/Desktop/CourseDev/Unit 4/PresentationRScripts")
data<-read.csv("GolfData_missing.csv",stringsAsFactors = TRUE)


#Checking data types
str(data)
vis_miss(data)
dim(data)


#Approach 1 Remove upfront
data_clean1<-na.omit(data)
dim(data_clean1)
vis_miss(data_clean1)



#For imputation, we just apply to predictors.
#So first and last columns should not be included.

#Approach 2 Impute using the median
impute.median.info<-preProcess(data[,-c(1,11)],method="medianImpute")
data_clean2<-predict(impute.median.info,newdata=data)
dim(data_clean2)
vis_miss(data_clean2)

        #Sanity check to verify
        summary(data$AvgDrive)
        head(data)
        head(data_clean2)
       

#Approach 3 Impute using bagg trees
impute.bag.info<-preProcess(data[,-c(1,11)],method="bagImpute")
data_clean3<-predict(impute.bag.info,newdata=data)
dim(data_clean3)
vis_miss(data_clean3)
head(data_clean3)

#Approach 4 Impute using knn trees (predictors are converted to z scores first)
impute.knn.info<-preProcess(data[,-c(1,11)],method="knnImpute",k=5,knnSummary=mean)
data_clean4<-predict(impute.knn.info,newdata=data)
dim(data_clean4)
vis_miss(data_clean4)
head(data_clean4)  #See the z-scoring






