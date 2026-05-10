library(ggplot2)
library(e1071)
library(caret)
library(MASS)
library(reshape2)
library(kernlab)

NT <- read.csv("/Users/shrimpx/NTs/MD-CA3-2.csv")
#LYH <- read.csv("/Users/shrimpx/NTs/LYH_NTs.csv")
#head(NT)
data = NT[,2:40] #读取数据
data$Anxiety = factor(data$Anxiety) #字符串转化
#dt = scale(NT[,2:28])
#data = data.frame(dt, factor(data$Anxiety))

# 划分训练集与测试集
set.seed(123)
ind <- sample(2, nrow(data), replace = TRUE, prob = c(0.7, 0.3))
train <- data[ind == 1, ]
test <- data[ind == 2, ]

linear.tune <- tune.svm(Anxiety ~., data = train, kernal = "linear",
                        cost = seq(5, 10, 0.1))   #逐步寻找最佳cost
summary(linear.tune)

best.linear <- linear.tune$best.model
linear.test <- predict(best.linear, newdata = test)
linear.tab <- table(linear.test, test$Anxiety)
linear.tab
1-sum(diag(linear.tab))/sum(linear.tab)

poly.tune <- tune.svm(Anxiety ~ ., data = train, kernel = "polynomial",
                      degree = seq(0, 1.5, 0.1), coef0 = seq(0, 0.2, 0.1))
summary(poly.tune)
best.poly <- poly.tune$best.model
poly.test <- predict(best.poly, newdata = test)
poly.tab <- table(poly.test, test$Anxiety)
poly.tab
1-sum(diag(poly.tab))/sum(poly.tab)

rbf.tune <- tune.svm(Anxiety ~., data = train, kernal = "radial",
                     gamma = seq(0, 5, 0.1))
summary(rbf.tune)
best.rbf <- rbf.tune$best.model
rbf.test <- predict(best.rbf, newdata = test)
rbf.tab <- table(rbf.test, test$Anxiety)
rbf.tab
1-sum(diag(rbf.tab))/sum(rbf.tab)

sigmod.tune <- tune.svm(Anxiety ~., data = train, kernal = "sigmoid",
                        gamma = c(0.1, 0.5, 1, 2, 3, 4), 
                        coef0 = c(0.1, 0.5, 1, 2, 3, 4))
summary(sigmod.tune)
best.sigmod <- sigmod.tune$best.model
sigmod.test <- predict(best.sigmod, newdata = test)
sigmod.tab <- table(sigmod.test, test$Anxiety)
sigmod.tab
1-sum(diag(sigmod.tab))/sum(sigmod.tab)

#模型比较
confusionMatrix(linear.test, test$Anxiety)
confusionMatrix(poly.test, test$Anxiety)
confusionMatrix(rbf.test, test$Anxiety)
confusionMatrix(sigmod.test, test$Anxiety)

#model1 <- svm(Anxiety ~ . , data = data, kernel = "radial" ) #建模，Anxiety作为y
#SVM-分类机：C-classification。共五种：C-classification，nu-classification，one-classification(for novelty detection) ，eps-regression， nu-regression。

#SVM-核函数:radial。共四类：线性核函数（linear）、多项式核函数（polynomial）、径向基核函数（radial basis,RBF）和神经网络核函数（sigmoid）。
#summary(model1) #模型摘要
#x <- NT[,-20] #设置x
#pred <- predict(model1, x) #预测函数
#pred
#tab <- table(Predicted = pred, Actual = NT$Anxiety)
#tab
#1-sum(diag(tab))/sum(tab)#预测结果
#NT.train <- data.frame(NT, pred)
#NT.train$pred = factor(NT.train$pred)

set.seed(123)
rfeCNTL <- rfeControl(functions = caretFuncs, method = "cv", number = 5)
Poly.feature <- rfe(train[,-39], train[, 39], sizes = c(1:27), 
                   rfeControl = rfeCNTL, method = "svmPoly")
Poly.feature

Radial.feature <- rfe(train[,-39], train[, 39], sizes = c(1:27), 
                      rfeControl = rfeCNTL,  method = "svmRadial")
Radial.feature

predictors(Poly.feature)
predictors(Radial.feature)

xyplot(Poly.feature$results$Accuracy + Radial.feature$results$Accuracy ~
         Poly.feature$results$Variables, 
        ylab = "Accuracy", xlab = "Variables",
        auto.key = list(x = 1, y =0, corner = c(1, 0)),
       type = c("g", "p", "l"))

Poly.feature$bestSubset
Radial.feature$bestSubset

postResample(predict(Poly.feature, test[,-39]), test[,39])
postResample(predict(Radial.feature, test[,-39]), test[,39])
