library(dplyr)
library(tidyr)
library(infer)
library(ggplot2)


install.packages("car")
library(car)


install.packages("tinytex")




cancer <-read.csv('./cleaned_cancer_reg.csv')

#cancer



#-----------------------------------------------------------------------------------------------------------------------------------PLOT CORE VARS




plot(cancer$AvgHouseholdSize, cancer$incidenceRate,
     main = "cancer rate vs income", # Title of the plot
     xlab = "AvgHouseholdSize",             # Label for the x-axis
     ylab = "cancer rates",           # Label for the y-axis
     col = "blue",                 # Color of the points
     pch = 16)                     # Type of point symbol



plot(cancer$PctAnyCoverage, cancer$incidenceRate,
     main = "cancer rate vs income", # Title of the plot
     xlab = "PctAnyCoverage",             # Label for the x-axis
     ylab = "cancer rates",           # Label for the y-axis
     col = "blue",                 # Color of the points
     pch = 16)                     # Type of point symbol


plot(cancer$PctOtherRace, cancer$incidenceRate,
     main = "cancer rate vs income", # Title of the plot
     xlab = "PctOtherRace",             # Label for the x-axis
     ylab = "cancer rates",           # Label for the y-axis
     col = "blue",                 # Color of the points
     pch = 16)                     # Type of point symbol


plot(cancer$PctNoHS18_24, cancer$incidenceRate,
     main = "cancer rate vs income", # Title of the plot
     xlab = "PctNoHS18_24",             # Label for the x-axis
     ylab = "cancer rates",           # Label for the y-axis
     col = "blue",                 # Color of the points
     pch = 16)                     # Type of point symbol










#-----------------------------------------------------------------------------------------------------GENERATE MORE EXPLORATORY VISUALIZATIONS


# Plot to compare groups visually
#par(mfrow=c(1,1))
#boxplot( incidenceRate  ~  medIncome, data = cancer,
#        xlab = "income",
#        ylab = "cancer rates")



#plot(cancer$medIncome, cancer$incidenceRate,
 #    main = "cancer rate vs income", # Title of the plot
 #    xlab = "income",             # Label for the x-axis
 #    ylab = "cancer rates",           # Label for the y-axis
 #    col = "blue",                 # Color of the points
 #    pch = 16)                     # Type of point symbol



#cancerL30 <-  cancer %>%
#  filter(cancer$MedianAge <=30 )



#cancerG30L60 <-  cancer %>%
#  filter( (cancer$MedianAge >=30) & ((cancer$MedianAge <=60)) )


#plot(cancerL30$medIncome, cancerL30$incidenceRate,
 #    main = "cancer rate vs income in 0-30 year olds.", # Title of the plot
 #    xlab = "income",             # Label for the x-axis
 #    ylab = "cancer rates",           # Label for the y-axis
 #    col = "blue",                 # Color of the points
  #   pch = 16)                     # Type of point symbol




#plot(cancerG30L60$medIncome, cancerG30L60$incidenceRate,
  #   main = "cancer rate vs income in 30-60 year olds.", # Title of the plot
  #   xlab = "income",             # Label for the x-axis
 #    ylab = "cancer rates",           # Label for the y-axis
 #    col = "blue",                 # Color of the points
     
     
   #  pch = 16)                     # Type of point symbol




#-----------------------------------------------------------------------------------------------------------------------------------PERFORM BASIC TESTS


#-----------------------------------------------------------------------Create correlation matrix for target variables. 

cmat<-cor(cancer[, sapply(cancer, is.numeric)])
cmat


#print(cmat)
#View(cmat)


#-----------------------------------------------------------------------CREATE THREE CATEGORIES OF DATA




increment <- 700/3



cancer <- cancer %>%
  mutate(csev=ifelse((0 <  cancer$incidenceRate) & ( cancer$incidenceRate <= increment) , "low" , 
                     
                     
                     ifelse((increment <  cancer$incidenceRate) & ( cancer$incidenceRate <= 2*increment) , "med" , 
                            
                            ifelse((increment*3 < incidenceRate), "high" , "high" 
                                   
                                   
                            ))
                     
  ))




cancer$csev <- factor(cancer$csev,
                      levels = c("low", "med", "high"),
                      ordered = TRUE)
     

#-----------------------------------------------------------------------CREATE BOXPLOTS FOR TARGET VARIABLES:


#Plot to compare groups visually
par(mfrow=c(1,1))
boxplot(  AvgHouseholdSize  ~  csev, data = cancer,
         xlab = "cancer rates",
         ylab = "AvgHouseholdSize")


#Plot to compare groups visually
par(mfrow=c(1,1))
boxplot(   PctAnyCoverage  ~  csev, data = cancer,
          xlab = "cancer rates",
          ylab = " PctAnyCoverage")


#Plot to compare groups visually
par(mfrow=c(1,1))
boxplot(   PctOtherRace  ~  csev, data = cancer,
           xlab = "cancer rates",
           ylab = "PctOtherRace")


#Plot to compare groups visually
par(mfrow=c(1,1))
boxplot(   PctNoHS18_24  ~  csev, data = cancer,
           xlab = "cancer rates",
           ylab = "PctNoHS18_24")


#-----------------------------------------------------------------------TEST FOR NORMALICY 

by(cancer$AvgHouseholdSize, cancer$csev, shapiro.test) #at least one not normal

by(cancer$PctAnyCoverage, cancer$csev, shapiro.test) #at least one not normal

by(cancer$PctOtherRace, cancer$csev, shapiro.test) #at least one not normal

by(cancer$PctNoHS18_24, cancer$csev, shapiro.test) #at least one not normal


#-----------------------------------------------------------------------ATTEMPT LOG/SQRT transformation


cancer$logAvgHouseholdSize <-log(cancer$AvgHouseholdSize)
cancer$sqrtAvgHouseholdSize <-sqrt(cancer$AvgHouseholdSize)

cancer$logPctAnyCoverage      <- log1p(cancer$PctAnyCoverage)
cancer$sqrtPctAnyCoverage     <- sqrt(cancer$PctAnyCoverage)

cancer$logPctOtherRace        <- log1p(cancer$PctOtherRace)
cancer$sqrtPctOtherRace       <- sqrt(cancer$PctOtherRace)

cancer$logPctNoHS18_24        <- log1p(cancer$PctNoHS18_24)
cancer$sqrtPctNoHS18_24       <- sqrt(cancer$PctNoHS18_24)


#-----------------------------------------------------------------------TEST NORMALICY OF TRANSFORMED DATA


by(cancer$logAvgHouseholdSize,  cancer$csev, shapiro.test) #at least one not normal
by(cancer$logPctAnyCoverage,      cancer$csev, shapiro.test) #at least one not normal
by(cancer$logPctOtherRace,        cancer$csev, shapiro.test) #at least one not normal
by(cancer$logPctNoHS18_24,        cancer$csev, shapiro.test) #at least one not normal


by(cancer$sqrtAvgHouseholdSize,  cancer$csev, shapiro.test) #at least one not normal
by(cancer$sqrtPctAnyCoverage,      cancer$csev, shapiro.test) #at least one not normal
by(cancer$sqrtPctOtherRace,        cancer$csev, shapiro.test) #at least one not normal
by(cancer$sqrtPctNoHS18_24,        cancer$csev, shapiro.test) #at least one not normal





#-----------------------------------------------------------------------Perform  non parametric t tests on data 

kruskal.test(cancer$AvgHouseholdSize ~ cancer$csev) 

kruskal.test(cancer$PctAnyCoverage ~ cancer$csev) 

kruskal.test(cancer$PctOtherRace ~ cancer$csev) 

kruskal.test(cancer$PctNoHS18_24 ~ cancer$csev) 


#-----------------------------------------------------------------------Perform non parametric POST HOC TESTS

# For non-normal data, the post-hoc test is called Dunn's test
install.packages("dunn.test")
library(dunn.test)
# dunn.test: multiple comparison. which pair is different?
#dunn.test(chocolate$Flavor, chocolate$Type)



dunn.test(cancer$AvgHouseholdSize , cancer$csev) 

dunn.test(cancer$PctAnyCoverage , cancer$csev) 

dunn.test(cancer$PctOtherRace , cancer$csev) 

dunn.test(cancer$PctNoHS18_24 , cancer$csev) 


#-----------------------------------------------------------------------------------------------------------------------------------CREATE MULTIPLE REGRESSION MODEL




#-----------------------------------------------------------------------start with most complicated modal



#basic modal with all variables.
tot_cancer_model = lm(incidenceRate ~ 
                      
                     
                        popEst2015 +
                        povertyPercent +
                        studyPerCap +
                        MedianAge +
                        MedianAgeMale +
                        MedianAgeFemale +
                        AvgHouseholdSize +
                        PercentMarried +
                        PctNoHS18_24 +
                        PctHS18_24 +
                        PctSomeCol18_24 +
                        PctBachDeg18_24 +
                        PctHS25_Over +
                        PctBachDeg25_Over +
                        PctEmployed16_Over +
                        PctUnemployed16_Over +
                        PctPrivateCoverage +
                        PctPrivateCoverageAlone +
                        PctEmpPrivCoverage +
                        PctPublicCoverage +
                        PctPublicCoverageAlone +
                        PctAnyCoverage +
                        PctBlack +
                        PctAsian +
                        PctOtherRace +
                        BirthRate +
                        highPoverty +
                        highMarriage +
                        highCoverage 
                        
                      
                        
                        
                        , data = cancer)

coef(tot_cancer_model)

summary(tot_cancer_model)


par(mfrow=c(2,2))
plot(tot_cancer_model)


#vif(tot_cancer_model)  #Error in vif.default(tot_cancer_model) : there are aliased coefficients in the model

# there is perfect colinearity so modal must be remade. 

#----------------------------------------------------------------------- Get confidence intervals
confint(tot_cancer_model)


#----------------------------------------------------------------------- Create refined modal 1. 





#basic modal with all variables.
ref1_cancer_model = lm(incidenceRate ~ 
                        
                        
                         popEst2015 +
                         povertyPercent +
                         studyPerCap +
                         MedianAge +
                         AvgHouseholdSize +
                         PercentMarried +
                         PctNoHS18_24 +
                         PctUnemployed16_Over +
                         PctEmpPrivCoverage +
                         PctBlack +
                         PctAsian +
                         PctOtherRace +
                         BirthRate +
                         highMarriage 
                      
                      
                      
                      
                      , data = cancer)

coef(ref1_cancer_model)

summary(ref1_cancer_model)


par(mfrow=c(2,2))
plot(ref1_cancer_model)


vif(ref1_cancer_model)

#----------------------------------------------------------------------- Get confidence intervals
confint(ref1_cancer_model)



#----------------------------------------------------------------------- Create refined modal 2. 



#basic modal with only high cc variables. 

cancer_model = lm(incidenceRate ~ PctNoHS18_24 + PctOtherRace + PctAnyCoverage + AvgHouseholdSize, data = cancer)
coef(cancer_model)

summary(cancer_model)


summary(cancer[, c("incidenceRate",
                   "PctNoHS18_24",
                   "PctOtherRace",
                   "PctAnyCoverage",
                   "AvgHouseholdSize")])


par(mfrow=c(2,2))
plot(cancer_model)


#----------------------------------------------------------------------- Get confidence intervals
confint(cancer_model)



colnames(cancer)



