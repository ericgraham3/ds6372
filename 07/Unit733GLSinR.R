library(nlme)      #For gls
library(tidyverse) #For summary stats
library(reshape2)  #For correlogram
library(Hmisc)     #For correlogram
library(emmeans)   #For contrasts  

#Turner's Correlogram Function
cor.gram<-function(mymodel,subid,timeid){
  r.raw<- residuals(mymodel)
  r.frame<-data.frame(sub=subid,time=timeid,resids=r.raw)
  
  
  r.wide<-acast(r.frame,sub~time,value.var="resids")
  r.cor<-rcorr(r.wide)$r
  #r.time<-as.numeric(colnames(r.cor))
  r.tall<-data.frame(rows=rownames(r.cor)[row(r.cor)], vars=colnames(r.cor)[col(r.cor)],
                     values=c(r.cor))
  r.tall$d<-abs(as.numeric(r.tall$rows)-as.numeric(r.tall$vars))
  r.tall<-aggregate(values~d,data=r.tall,function(x){tanh(mean(atanh(x)))})
  r.tall
}



#IFIT Data Set
setwd("~/Desktop/CourseDev/Unit 7/PresentationRScripts")
data<-read.csv(file="FluStudy.csv",stringsAsFactors = T)
View(data)

#Cleaning up variable names
names(data)[6]<-"Status"
data<-data[1:136,]
View(data)

#Summary stats by time and status
statsIFN<-data %>%
  group_by(Status,Hours) %>%
  summarise(
    count=n(),
    IFIT=mean(IFITM3),
    sdIFIT=sd(IFITM3)/sqrt(count),
    lower=IFIT-2*sdIFIT,
    upper=IFIT+2*sdIFIT
  )

statsIFN

#Creating mean plots
prof.mean<-ggplot(statsIFN,aes(x=Hours,y=IFIT,color=Status,shape=Status))+
  geom_line()+
  geom_point(size=2.5)+
  labs(y="Mean IFITM3 Expression Values")+
  scale_color_manual(values=c("black","skyblue"))+
  scale_shape_manual(values=c(15,16))+
  ylim(9,15.5)+
  guides(shape="none")+
  theme_bw()

prof.mean
prof.mean+geom_errorbar(aes(ymin=lower,ymax=upper,color=Status),width=2)


ggplot(statsIFN, aes(x=Hours, y=IFIT, color=Status, shape=Status)) +
  geom_line(aes(x=Hours, y=IFITM3, group=Subject, color=" Asymp Patients"), data=data[data$Status == 'Asymp',]) +
  geom_line(aes(x=Hours, y=IFITM3, group=Subject, color=" Symp Patients"), data=data[data$Status == 'Symp',]) +
  geom_line() +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.5) +
  geom_point(size = 2.5) + 
  labs(color="Status", x="Hours", y = "Mean IFITM3 Expression Values") +
  ylim(9, 15.5) + 
  scale_color_manual(values = c("grey90", "grey70", "black", "skyblue")) +
  scale_shape_manual(values=c(15,16)) +
  guides(shape="none") + 
  facet_wrap(~Status, nrow = 1) +
  theme_bw()

#Creating a second time variable that is categorical
#typically need both a time variable that is numeric and categorical
data$Hours.Fac<-factor(data$Hours)


#Fitting a regression model
mymodel<-lm(IFITM3~Hours.Fac+Status+Hours.Fac:Status,data=data)

#Getting correlogram
mycorgram<-cor.gram(mymodel,subid=data$Subject,timeid=data$Hours) #time must be numeric
mycorgram



ggplot(mycorgram,aes(x=d,y=values))+geom_point()+geom_smooth(method="loess",size=1.5)+
  ggtitle("Correlogram of IFITM3 Residuals")+
  xlab("Distance between residuals (HRS)")




#Example of fitting a repeated measures model

#Compound Symmetry
CS<-gls(IFITM3~Hours.Fac*Status,data=data,correlation=corCompSymm(form=~1|Subject))

#Autoregressive
AR1<-gls(IFITM3~Hours.Fac*Status,data=data,correlation=corExp(form=~Hours|Subject))

#Unstructured (observations must be sorted in order over time)
UN<-gls(IFITM3~Hours.Fac*Status,data=data,correlation=corSymm(form=~1|Subject))


plot(CS)
hist(CS$residuals)

#Unstructured is the winner
AIC(CS)
AIC(AR1)
AIC(UN)

anova(UN)



#Creating some reports
######################

#Comparing changes from time point to baseline
results<-emmeans(UN,~Hours.Fac|Status,mode="df.error")
comparisons<-contrast(results, "trt.vs.ctrl",ref=1,combine = TRUE, adjust = "bonferroni",interaction=T)


#Result table
comparisons

#Graphing the fitted model
emmip(results,Status~Hours.Fac)

#Graphing all of the comparisons
plot(comparisons,horizontal=F)
confint(comparisons)




#Comparing changes between status at each time point
results2<-emmeans(UN,~Status|Hours.Fac,mode="df.error")
comparisons2<-contrast(results2, "pairwise", combine = TRUE, adjust = "bonferroni")

#Result table
comparisons2     #this table doesnt do any multiple testing

comparisons2.update<-update(comparisons2[1]+comparisons2[2]+comparisons2[3]+comparisons2[4]+
         comparisons2[5]+comparisons2[6]+comparisons2[7]   )

comparisons2.update

#Graphing all of the comparisons with bonferroni correction
plot(comparisons2.update,horizontal=T)
confint(comparisons2.update)
