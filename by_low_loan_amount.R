rm(list = ls())
library(caret)
library(e1071)
library(pROC)
library(randomForest)
library(iml)


library(ggplot2)
library(lattice)


library(vtable)
library(kableExtra)



setwd("D:/Parvati_Nov_2020/Simulation Consumer Lending Discrimination/Cleaned Data HMDA NY")

mydata<-read.csv("data.csv", header = TRUE)

attach(mydata)
View(mydata)

names(mydata)
summary(mydata$response)

RaceData=data.frame(mydata, as.factor(response))
sum(as.factor(RaceData$response) == "1")
#10014
sum(as.factor(RaceData$response) == "0")
#147255


# Rename column names
names(RaceData)[names(RaceData) == "as.factor.response."] <- "factor_Response"
colnames(RaceData)
sum(as.factor(RaceData$factor_Response) == "1")

data1 <- RaceData[, c("response", "factor_Response", "loan_type", "loan_purpose", "applicant_race_1", "applicant_sex_name", "loan_amount_000s", "applicant_income_000s", "lien_status")]
colnames(data1)

Ln_Loan_Amount=log(data1$loan_amount_000s)
Ln_Income=log(data1$applicant_income_000s)
#amount_income= (data1$loan_amount_000s/data1$applicant_income_000s)

data1 =data.frame(data1 ,Ln_Loan_Amount)
data1 =data.frame(data1 ,Ln_Income)
#data1 =data.frame(data1 ,amount_income)

#sumtable(data1, vars = c('Ln_Income', 'Ln_Loan_Amount', 'amount_income'))

colnames(data1)
View(data1)

library(dplyr)
n_distinct(data1$loan_type)
data1$loan_type <- ifelse(data1$loan_type == '1', "0", "1")
data1 =data.frame(data1, loan_type)

View(data1)
n_distinct(data1$loan_type)
summary(data1$loan_type)
data1$loan_type <- as.numeric(data1$loan_type)
summary(data1$loan_type)

summary(data1)
sumtable(data1, vars = c('response', 'loan_type', 'Ln_Income', 'Ln_Loan_Amount', 'lien_status'))
sumtable(data1, vars = c('Ln_Income', 'Ln_Loan_Amount'))


colnames(data1)


n_distinct(data1$applicant_sex_name)
gender <- ifelse(data1$applicant_sex_name == 'Male', "1", "0")
data1 =data.frame(data1, gender)
View(data1)

n_distinct(data1$loan_purpose)
purpose <- ifelse(data1$loan_purpose == '3', "1", "0")
data1 =data.frame(data1, purpose)

#Data<-data.frame(data1, as.factor(data1$loan_type), as.factor(data1$loan_purpose), as.factor(data1$applicant_race_1), as.factor(data1$applicant_sex_name), as.factor(data1$lien_status))
#names(Data)

Data<-data.frame(data1, as.factor(data1$loan_type), as.factor(data1$purpose), as.factor(data1$applicant_race_1), as.factor(data1$gender), as.factor(data1$lien_status))
names(Data)

names(Data)[names(Data) == "as.factor.data1.loan_type."] <- "factor_loan_type"
names(Data)[names(Data) == "as.factor.data1.purpose."] <- "factor_loan_purpose"
names(Data)[names(Data) == "as.factor.data1.applicant_race_1."] <- "factor_Race"
names(Data)[names(Data) == "as.factor.data1.gender."] <- "factor_gender"
names(Data)[names(Data) == "as.factor.data1.lien_status."] <- "factor_lien_status"

colnames(Data)
sumtable(data1, vars = c('response', 'applicant_race_1', 'gender', 'Ln_Income', 'Ln_Loan_Amount', 'purpose', 'lien_status', 'loan_type'))


median(Data$Ln_Loan_Amount)
lowloanamount=ifelse (Ln_Loan_Amount <=5.365976,1,0)
Data =data.frame(Data ,lowloanamount)

colnames(Data)
View(Data)

# subset by loan_amount condition
LOW_Amount=subset(Data, lowloanamount == '1')
colnames(LOW_Amount)

View(LOW_Amount)
n_distinct(LOW_Amount$lowloanamount)


#names(LOW_Amount)[names(LOW_Amount) == "as.factor.data1.loan_type."] <- "factor_loantype"
#names(LOW_Amount)[names(LOW_Amount) == "as.factor.data1.loan_purpose."] <- "factor_loanpurpose"
#names(LOW_Amount)[names(LOW_Amount) == "as.factor.data1.applicant_race_1."] <- "factor_applicantrace"
#names(LOW_Amount)[names(LOW_Amount) == "as.factor.data1.applicant_sex_name."] <- "factor_applicantgender"
#names(LOW_Amount)[names(LOW_Amount) == "as.factor.data1.lien_status."] <- "factor_lien"

colnames(LOW_Amount)

Data0 <- LOW_Amount[, c("factor_Response", "factor_loan_type", "factor_loan_purpose", "factor_Race", "factor_gender", "factor_lien_status", "Ln_Income")]

colnames(Data0)
View(Data0)

summary(Data0)


library(ROSE)


# imbalance on training set
table(Data0$factor_Response)

# balanced data set with both over and under sampling
data.balanced.ou <- ovun.sample(factor_Response~factor_Race+factor_loan_type
                                +factor_loan_purpose
                                +factor_gender
                                +Ln_Income+ factor_lien_status, data=Data0,
                                N=nrow(Data0), p=0.5, 
                                seed=1, method="both")$data

table(data.balanced.ou$factor_Response)

# balanced data set with over-sampling
data.balanced.over <- ovun.sample(factor_Response~factor_Race+factor_loan_type
                                  +factor_loan_purpose
                                  +factor_gender
                                  +Ln_Income+ factor_lien_status, data=Data0, 
                                  p=0.5, seed=1, 
                                  method="over")$data

table(data.balanced.over$factor_Response)

# balanced data set with under-sampling
data.balanced.under <- ovun.sample(factor_Response~factor_Race+factor_loan_type
                                   +factor_loan_purpose
                                   +factor_gender
                                   +Ln_Income+ factor_lien_status, data=Data0, 
                                   p=0.5, seed=1, 
                                   method="under")$data

table(data.balanced.under$factor_Response)

#write.csv(data.balanced.ou,"data_balanced_ou_lowamount_NEW.csv", row.names = TRUE)
#write.csv(data.balanced.over,"data_balanced_over_lowamount_NEW.csv", row.names = TRUE)
#write.csv(data.balanced.under,"data_balanced_under_lowamount_NEW.csv", row.names = TRUE)

set.seed(101)
trainIndex <- createDataPartition(data.balanced.ou$factor_Response,p=0.70,list=FALSE)

TRAIN_ou <- data.balanced.ou[trainIndex,] 
sum(as.factor(TRAIN_ou$factor_Race) == "1")
#3325; P(AA)=0.0606
sum(as.factor(TRAIN_ou$factor_Race) == "0")
#51537; P(W)=0.9394

#Total:54862


TEST_ou <- data.balanced.ou[-trainIndex,]


set.seed(101)
trainIndex <- createDataPartition(data.balanced.over$factor_Response,p=0.70,list=FALSE)

TRAIN_over <- data.balanced.over[trainIndex,] 
sum(as.factor(TRAIN_over$factor_Race) == "1")
#6365; P(AA)=0.0617
sum(as.factor(TRAIN_over$factor_Race) == "0")
#96782; P(W)=0.9383

#Total:103147

TEST_over <- data.balanced.over[-trainIndex,]

set.seed(101)
trainIndex <- createDataPartition(data.balanced.under$factor_Response,p=0.70,list=FALSE)

TRAIN_under <- data.balanced.under[trainIndex,]
sum(as.factor(TRAIN_under$factor_Race) == "1")
#400; P(AA)=0.0611
sum(as.factor(TRAIN_under$factor_Race) == "0")
#6149; P(W)=0.9389

#Total:6549

TEST_under <- data.balanced.under[-trainIndex,]

###################################### LR ##############################################

Lmodel <- glm(factor_Response~factor_loantype
              +factor_loanpurpose
              +factor_applicantgender+factor_applicantrace
              +Ln_Income+ factor_lien, data=TRAIN_over, family = "binomial")

summary(Lmodel) 


TEST_over$prob_1 <- predict(Lmodel, TEST_over, type = 'response')
#TEST_under=data.frame(TEST_under, as.factor(TEST_under$prob_1))


test_roc1 = roc(TEST_over$factor_Response ~ TEST_over$prob_1, plot = TRUE, print.auc = TRUE)

coords(test_roc1, "best", ret = "threshold", best.method="closest.topleft")


# threshold = 0.5094136


#50.9% threshold - predictions
glm.probs1= predict(Lmodel, TEST_over, type="response")
glm.pred= rep("0",44205)
glm.pred[glm.probs1>0.5094136]="1"


#Create confusion matrix - 55.9% threshold
table(as.factor(glm.pred), TEST_over$factor_Response)



###
names(TRAIN_over)
X_tr = TRAIN_over[which(names(TRAIN_over) != "factor_Response")]
names(X_tr)
dim(X_tr)

predictor = Predictor$new(Lmodel, data = X_tr, y = TRAIN_over$factor_Response)

# Feature Importance
## Shifting each future, and measring how much the performance drops ## 
imp = FeatureImp$new(predictor, loss = "ce")
plot(imp)

# Shapley value. Assume that for 1 data point, the feature values play a game together, in which 
# they get the prediction as payout. Tells us how fairly distibute the payout among the feature values. 
#View(X)
shapley = Shapley$new(predictor, x.interest = X_tr[1,])
shapley$plot()

# Reuse the object to explain other data points 
shapley$explain(x.interest = X_tr[2,])
shapley$plot()

library("dplyr")
# Loop through the samples, explaining one instance at a time.
shap_values <- vector("list", nrow(X_tr))  # initialize the results list.
system.time({
  for (i in seq_along(shap_values)) {
    set.seed(224)
    shap_values[[i]] <- iml::Shapley$new(predictor, x.interest = X_tr[i, ],
                                         sample.size = 10)$results
    shap_values[[i]]$sample_num <- i  # identifier to track our instances.
  }
  data_shap_values <- dplyr::bind_rows(shap_values)  # collapse the list.
})

# Save an object to a file
saveRDS(shap_values, file = "local_shapley_training_LR_lowamount_logover.rds")

######### RF #########

rf.Race=randomForest(factor_Response~factor_loan_type
                     +factor_loan_purpose+factor_Race
                     +factor_gender
                     +Ln_Income+ factor_lien_status, data=TRAIN_under, type='classification', mtry=2,ntree=1000, importance=TRUE)
summary(rf.Race)
yhat.rf = predict(rf.Race,newdata=TEST_under)
table(as.factor(yhat.rf),TEST_under$factor_Response)

#  0   1
#0 948 687
#1 450 721

library(pROC)
roc_obj <- roc(TEST_under$factor_Response, as.numeric(yhat.rf))
auc(roc_obj)
# Area under the curve: 0.5951

names(TRAIN_under)
X_tr = TRAIN_under[which(names(TRAIN_under) != "factor_Response")]
names(X_tr)
dim(X_tr)

predictor = Predictor$new(rf.Race, data = X_tr, y = TRAIN_under$factor_Response)

# Feature Importance
## Shifting each future, and measring how much the performance drops ## 
imp = FeatureImp$new(predictor, loss = "ce")
plot(imp)

# Shapley value. Assume that for 1 data point, the feature values play a game together, in which 
# they get the prediction as payout. Tells us how fairly distibute the payout among the feature values. 
#View(X)
shapley = Shapley$new(predictor, x.interest = X_tr[1,])
shapley$plot()

# Reuse the object to explain other data points 
shapley$explain(x.interest = X_tr[2,])
shapley$plot()

library("dplyr")
# Loop through the samples, explaining one instance at a time.
shap_values <- vector("list", nrow(X_tr))  # initialize the results list.
system.time({
  for (i in seq_along(shap_values)) {
    set.seed(224)
    shap_values[[i]] <- iml::Shapley$new(predictor, x.interest = X_tr[i, ],
                                         sample.size = 10)$results
    shap_values[[i]]$sample_num <- i  # identifier to track our instances.
  }
  data_shap_values <- dplyr::bind_rows(shap_values)  # collapse the list.
})

# Save an object to a file
saveRDS(shap_values, file = "local_shapley_training_RF_undersample_NEW.rds")


