auto <- read.csv("/Users/Lindy/Desktop/My Data Science-Syracuse/IST 707 Data Analytics/final project/AutoCLV.csv")
library(ggplot2)
library(rminer)
library(e1071)
# Introduction
#Customer lifetime value is the total worth to a business of a customer over the whole period of their relationship. 
#It’s an important metric as it costs less to keep existing customers than it does to acquire new ones, 
#so increasing the value 
#of your existing customers is a great way to drive growth.

#Knowing the CLV helps businesses develop strategies to acquire new customers and retain existing 
#ones while maintaining profit 
#margins.

# The simplest formula for measuring CLV is:

#Customer revenue per year
#multiplied by
#Duration of the relationship in years
#minus
#Total costs of acquiring and serving the customer
#= CLV

str(auto)
head(auto)
# Number of total customers

nrow(auto)
# State Distribution
state.distribution <- table(auto$State)
dfstate.distribution <- as.data.frame(state.distribution)
colnames(dfstate.distribution) <- c("State", "Number of Customer")
plot.SD <- plot(dfstate.distribution, main = "State Distributions")
plot.SD

# CLV and State Distribution
CLV.statedf <- data.frame(auto$State, auto$Customer.Lifetime.Value)
CLV.state <- tapply(CLV.statedf$auto.Customer.Lifetime.Value, CLV.statedf$auto.State, sum)
CLV.state
plot.CLV.state <- barplot(CLV.state, main = "CLV vs. State Distribution")
plot.CLV.state

# CLV mean by state
CLV.stateMean <- tapply(CLV.statedf$auto.Customer.Lifetime.Value, CLV.statedf$auto.State, mean)
CLV.stateMean
plot.CLV.stateMean <- barplot(CLV.state, main = "CLV Mean By State")
plot.CLV.stateMean

# CLV and Education Distribution
CLV.educationdf <- data.frame(auto$Customer.Lifetime.Value, auto$Education)
CLV.education <- tapply(CLV.educationdf$auto.Customer.Lifetime.Value, CLV.educationdf$auto.Education, sum)
CLV.education
plot.CLV.education <- barplot(CLV.education, main = "CLV vs. Education Distribution")
plot.CLV.education

# CLV mean by education
CLV.educationMean <- tapply(CLV.educationdf$auto.Customer.Lifetime.Value, CLV.educationdf$auto.Education, mean)
CLV.educationMean
plot.CLV.educationMean <- barplot(CLV.educationMean, main = "CLV vs. Education Distribution")
plot.CLV.educationMean

# CLV and Gender
CLV.genderdf <- data.frame(auto$Customer.Lifetime.Value, auto$Gender)
CLV.gender <- tapply(CLV.genderdf$auto.Customer.Lifetime.Value, CLV.genderdf$auto.Gender, mean)
CLV.gender
plot.CLV.gender <- barplot(CLV.gender, main = "Average CLV Distribution For Gender")
plot.CLV.gender

# CLV and Incomebin
CLV.IBdf <- data.frame(auto$Customer.Lifetime.Value, auto$IncomeBin)
CLV.IB <- tapply(CLV.IBdf$auto.Customer.Lifetime.Value, CLV.IBdf$auto.IncomeBin, mean)
CLV.IB
plot.CLV.IB <- barplot(CLV.IB, main = "Average CLV Distribution in Each Incomebin")
plot.CLV.IB

# Discover the correlations between variables
premium.CLV <- ggplot(data=auto, aes(x=Customer.Lifetime.Value, y=Monthly.Premium.Auto)) +geom_point()
premium.CLV <- premium.CLV + ggtitle("Potential Correlation Between CLV and Monthly Premium Auto")
premium.CLV 
# The positive correlation is observed. 

complaints.CLV <- ggplot(data=auto, aes(x=Customer.Lifetime.Value, y=Number.of.Open.Complaints)) +geom_point()
complaints.CLV <- complaints.CLV + ggtitle("Potential Correlation Between CLV and Number Of Open Complaints")
complaints.CLV
# More complaints tend to receive lower CLV

#ToTal complaints
totalClaim.CLV <-  ggplot(data=auto, aes(x=Customer.Lifetime.Value, y=Total.Claim.Amount)) +geom_point()
totalClaim.CLV <- totalClaim.CLV + ggtitle("Potential Correlation Between CLV and Total Complaints")
totalClaim.CLV
ggplot(data=auto, aes(x=Customer.Lifetime.Value, y=Total.Claim.Amount)) +geom_point()

# Coverage VS CLV
coverage.CLV <- ggplot(data = auto, aes(x = Customer.Lifetime.Value, y = Coverage)) + geom_point()
coverage.CLV <- coverage.CLV + ggtitle("Potential Correlation Between CLV and Coverage")
coverage.CLV
# Interestinly, the coverage does not affect much about CLV

# Employment VS CLV
employeement.CLV <- ggplot(data = auto, aes(x = Customer.Lifetime.Value, y = EmploymentStatus)) + geom_point()
employeement.CLV <- employeement.CLV + ggtitle("Potential Correlation Between CLV and Employeement Status")
employeement.CLV

# Sales Channel vs CLV
SalesChannel.CLV <- ggplot(data = auto, aes(x = Customer.Lifetime.Value, y = Sales.Channel)) + geom_point()
SalesChannel.CLV <- SalesChannel.CLV + ggtitle("Potential Correlation Between CLV and Sales Channel")
SalesChannel.CLV

# Vechicle vs CLV
vehicleClass.CLV <- ggplot(data = auto, aes(x = Customer.Lifetime.Value, y = Vehicle.Class)) + geom_point()
vehicleClass.CLV <- vehicleClass.CLV + ggtitle("Potential Correlation Between CLV and Vehicle Class")
vehicleClass.CLV

# Vehicle Size vs CLV
Vehicle.Size.CLV <- ggplot(data = auto, aes(x = Customer.Lifetime.Value, y = Vehicle.Size)) + geom_point()
Vehicle.Size.CLV <- Vehicle.Size.CLV + ggtitle("Potential Correlation Between CLV and Vehicle Size")
Vehicle.Size.CLV

# Models -- nb
auto$Monthly.Premium.Auto <- factor(auto$Monthly.Premium.Auto)
Number.of.Open.Complaints <- factor(auto$Number.of.Open.Complaints)
Number.of.Policies <- factor(auto$Number.of.Policies)
myvars = c("Response", "EmploymentStatus", "Monthly.Premium.Auto", "Number.of.Policies", "Policy.Type", "IncomeBin", "CLV_Bins" )
#myvars = c("Response", "EmploymentStatus", "Monthly.Premium.Auto", "Renew.Offer.Type", "IncomeBin", "CLV_Bins" ) 
#--0.8713738



# Split train data and test data
nrow <- nrow(auto)
holdout <- holdout(1:nrow, ratio = 0.6, internalsplit = FALSE, mode = "random", seed = 11)
traindata <- auto[holdout$tr,]
testdata <- auto[holdout$ts,]
newtrain <- traindata[myvars]
newtest <- testdata[myvars]



# nb
NB <- naiveBayes(Response~., data = newtrain, laplace = 1, na.action = na.pass)

NB.predict <- predict(NB, newdata=newtest, type=c("class"))

newtest.predict <- cbind(newtest$Response, NB.predict)
correct.pred <- length(which(newtest$Response == NB.predict))
accuracy.NB <- correct.pred / nrow(newtest.predict)
accuracy.NB

table(predicted = NB.predict, actual = newtest$Response)

# 10 folds cross validation

set.seed(100)
n <- nrow(traindata)
kfolds <- 10
trainfolds <- split(sample(1:n), 1:kfolds)

all.accuracy <- c()
for (k in 1: kfolds){
  test.kfolds <- traindata[trainfolds[[k]],]
  train.kfolds <- traindata[-trainfolds[[k]],]
  #tree1.model <- rpart(author~., data = train.kfolds, method = "class", control = rpart.control(cp = 0))
  #predict.tree1 <- predict(tree1.model, test.kfolds, type = "class")
  #test.kfoldsnew <- cbind(test.kfolds, predict.tree1)
  #correct <- length(which(test.kfoldsnew$author == test.kfoldsnew$predict.tree1))
  #accuracy.kfolds <- correct / nrow(test.kfoldsnew)
  #all.accuracy <- append(all.accuracy, accuracy.kfolds)
  NB <- naiveBayes(Response~., data = train.kfolds, laplace = 1, na.action = na.pass)
  
  NB.predict <- predict(NB, newdata=test.kfolds, type=c("class"))
  newtest.predict <- cbind(test.kfolds$Response, NB.predict)
  correct.pred <- length(which(test.kfolds$Response == NB.predict))
  accuracy.NB <- correct.pred / nrow(newtest.predict)
  all.accuracy <- append(all.accuracy, accuracy.NB)
}

mean(all.accuracy)
