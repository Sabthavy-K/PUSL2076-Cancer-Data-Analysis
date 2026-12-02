install.packages("tidyverse")
library(tidyverse)

install.packages("pROC")
library(pROC)

install.packages("randomForest")
library(randomForest)

cancer_data <- read.csv( "C:\\Users\\LENOVO\\Desktop\\R Project\\dataset\\global_cancer_patients_2015_2024.csv" )
View(cancer_data)
head(cancer_data)
tail(cancer_data)
summary(cancer_data)
 

cancer_clean <- na.omit(cancer_data)
cancer_clean <- distinct(cancer_clean)

cancer_clean$Risk_Level <- ifelse(cancer_clean$Target_Severity_Score > 5 , "High Risk", "Low Risk")
cancer_clean$Risk_Level <- as.factor(cancer_clean$Risk_Level)
cancer_clean$Gender <- as.factor(cancer_clean$Gender)
cancer_clean$Cancer_Type <- as.factor(cancer_clean$Cancer_Type)
cancer_clean$Cancer_Stage <- as.factor(cancer_clean$Cancer_Stage)


 ggplot(cancer_clean, aes(x = Cancer_Type, fill = Cancer_Type)) +
   geom_bar() + theme_minimal() + labs(title = "Patient Distribution by Cancer Type", x = "Cancer Type", y = "Count") + 
   theme(axis.text.x = element_text(angle = 45,hjust = 1))
 
 ggplot(cancer_clean, aes(x = Age, y = Treatment_Cost_USD, colour = Risk_Level )) +
   geom_point(alpha=0.5) + theme_minimal() + labs(title = "Age vs Treatment Cost by Risk Level",x = "Age",y =" Treatment Cost (USD)")
 
 
 ggplot(cancer_clean, aes(x = Cancer_Stage,y=Treatment_Cost_USD,fill = Cancer_Stage))+
   geom_boxplot() + theme_minimal()+labs(title = "Treatment Cost across Cancer Stages",x = "Cancer Stage", y = "Treatment Cost (USD)")
 
 
 reg_model<- lm(Treatment_Cost_USD ~ Age + Gender + Cancer_Stage + Smoking,data = cancer_clean)
 summary(reg_model)
 
 colnames(cancer_clean)
 cancer_clean$Risk_Level<-ifelse(cancer_clean$Target_Severity_Score>5,"High Risk","Low Risk")
 cancer_clean$Risk_Level<-as.factor(cancer_clean$Risk_Level)
 class_model <- glm(Risk_Level ~ Age + Obesity_Level,data=cancer_clean,family = "binomial")
 predictions <- predict(class_model,cancer_clean,type="response")
 predicted_class <- ifelse(predictions > 0.5 , "High Risk","Low Risk")
 predicted_class<- as.factor(predicted_class)
 
table(predicted=predicted_class,Actual=cancer_clean$Risk_Level)
 
 roc_curve <- roc(cancer_clean$Risk_Level,predictions)
 plot(roc_curve,main="ROC Curve for Risk Prediction",col="purple")
 auc(roc_curve)
 
 
 set.seed(123)
 train_indices<-sample(1:nrow(cancer_clean),0.8*nrow(cancer_clean))
 train_data<-cancer_clean[train_indices,]
 test_data<-cancer_clean[-train_indices,]
 
 
 rf_model <- randomForest(Risk_Level ~ Age + Smoking + Genetic_Risk + Obesity_Level,data=train_data,ntree=500)
 print(rf_model)
 varImpPlot(rf_model)
 
 rf_predictions <- predict(rf_model,test_data)
 table(predicted=rf_predictions,Actual=test_data$Risk_Level)