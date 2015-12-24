Welcome to the coursera_08 wiki!


#Coursera Machine Learning
#December 2015
#Course Project

#Set WD
setwd("C:/Users/Anthony/Documents/Coursera/08_machine/course_project")

#Load Packages
library(caret)

#Download Data
url1 <- "https://d396qusza40orc.cloudfront.net/predmachlearn/pml-training.csv"
download.file(url=url1, destfile="pml-training.csv")
url2 <- "https://d396qusza40orc.cloudfront.net/predmachlearn/pml-testing.csv"
download.file(url=url2, destfile="pml-testing.csv")

#Load Data
pmltrain<-read.csv("pml-training.csv")
pmltest<-read.csv("pml-testing.csv")

#Explore Data
str(pmltrain)
names(pmltrain)

str(pmltrain$classe)
table(pmltrain$classe)
plot(pmltrain$accel_forearm_y, col=pmltrain$classe)


#Cross Validate


#PCA
inTrain <- createDataPartition(y=pmltrain$classe, p=0.1, list=F)

train <- pmltrain[inTrain,]
test <- pmltrain[-inTrain,]

table(train$classe)
varlist <- grep("^roll|^pitch|^yaw|^gyro|^accel|^magnet|classe", names(train))
train1 <- train[,varlist]

modFit <- train(classe ~ . , method = "rf", data=train1, prox=T)
confusionMatrix(train1$classe, predict(modFit, train1))
confusionMatrix(test$classe, predict(modFit, test))
confusionMatrix(pmltest$classe, predict(modFit, pmltest))

pmltest$classe <- predict(modFit, pmltest)

pmltest[,c("user_name","classe")]

#preprocess using 80% PCA
preProc <- preProcess(train1[,-1], method="pca", thresh=.80)
trainHAR <- predict(preProc, train1[,-1])
modFit <- train(train1$classe ~ ., method="multinom", data=trainHAR)
testAD <- predict(preProc, testing[,-1])
confusionMatrix(testing$diagnosis, predict(modelFit1, testAD))

names(getModelInfo())



?dataPartition
smallpml <- pmltrain[c(1:5000),c(8:160)]
prComp <- prcomp(smallpml, na.rm = F)




str(smallpml1)







paste(toMatch, collapse="|")
paste(toMatch)

?grep
str(smallpml)


smallpml[,1:152] <- sapply(smallpml[,1:152], as.character)
smallpml[,1:152] <- sapply(smallpml[,1:152], as.numeric)

str(smallpml)
summary(smallpml)


prComp <- prcomp(smallpml, na.rm = T)
?prcomp

preProc <- preProcess(smallpml, method=c("knnImpute"), thresh=.90, na.remove=T)

smallpml1 <- predict(preProc, )

str(preProc)
?preProcess

summary(smallpml$kurtosis_yaw_belt)
