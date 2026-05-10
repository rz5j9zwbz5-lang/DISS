library(glmnet)
library(survival)
NT2 <- read.csv("/Users/shrimpx/NTs/MD-CA3-2.csv")

set.seed(123)
ind <- sample(2, nrow(data), replace = TRUE, prob = c(0.7, 0.3))
train <- NT2[ind == 1, ]
test <- NT2[ind == 2, ]

#将数据转化为矩阵
y<-as.matrix(NT2[,40])
x<-as.matrix(NT2[,2:39])

f1 = glmnet(x, y, family="binomial", nlambda=100, alpha=1) 
#这里alpha=1为LASSO回归，如果等于0就是岭回归
#参数 family 规定了回归模型的类型：
#family="gaussian" 适用于一维连续因变量（univariate）
#family="mgaussian" 适用于多维连续因变量（multivariate）
#family="poisson" 适用于非负次数因变量（count）
#family="binomial" 适用于二元离散因变量（binary）
#family="multinomial" 适用于多元离散因变量（category）
#我们这里结局指标是2分类变量，所以使用binomial
print(f1)
#把f1结果输出
#输出图形
plot(f1, xvar="lambda", label=TRUE)

#交叉验证
predict(f1, newx=as.matrix(NT2[,2:39]), type = "response")
cvfit=cv.glmnet(x,y)
plot(cvfit)

cvfit$lambda.min#求出最小值

cvfit$lambda.1se#求出最小值一个标准误的λ值

#得出这两个值后分别带进模型看一看
l.coef1<-coef(cvfit$glmnet.fit,s=cvfit$lambda.min,exact = F)
l.coef2<-coef(cvfit$glmnet.fit,s=cvfit$lambda.1se,exact = F)
l.coef1
l.coef2

best_lambda <- cvfit$lambda.1se
best_model <- glmnet(x, y, alpha = 1, lambda = best_lambda)
coef(best_model)

# 新观测
new = as.matrix(test[2:39])
predict(best_model, s = best_lambda, newx = new)

y_predicted <- predict(best_model, s = best_lambda, newx = new)
#find SST and SSE
sst <- sum((y - mean(test[,40]))^2)
sse <- sum((y_predicted - test[,40])^2)

#find R-Squared
rsq <- 1 - sse/sst
rsq
