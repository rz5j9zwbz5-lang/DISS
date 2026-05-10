library(randomForest)
#??randomForset #查看帮助

set.seed(71) #设置随机种子

RF_NT <- read.csv("/Users/shrimpx/NTs/MD-CA3-2.csv")
RF_NT <- data.frame(scale(RF_NT[,2:39]) , as.factor(RF_NT$Anxiety)) #转化为因子
str(RF_NT) #查看数据类型

NT.rf <- randomForest(as.factor.RF_NT.Anxiety. ~ ., data=RF_NT, importance=TRUE,
                        proximity=TRUE) #随机森林建模
print(NT.rf) #查看模型

NT.mds <- cmdscale(1 - NT.rf$proximity, eig=TRUE) #样本之间的距离
str(NT.mds)

plot(NT.mds$points, col = rep(c("red", "blue"), each = 50)) #绘制二维分布

NT.rf$importance #查看因素重要性

varImpPlot(NT.rf, main = "Variable Importance")
