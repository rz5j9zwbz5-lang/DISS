BiocManager::install('ropls')

library(vegan)
library(ropls) # PCA, PLS(-DA) and OPLS(-DA) for multivariate analysis and feature selection of omics data
library(ggforce) # Accelerating 'ggplot2'
library(ggplot2) # Create Elegant Data Visualisations Using the Grammar of Graphics
library(ggprism) # A 'ggplot2' Extension Inspired by 'GraphPad Prism'
# 假设mydata是你的代谢物数据框，mygroup是分组向量  
mydata <- read.table("/Users/shrimpx/NTs/MD-FC-PCA.csv",sep = ",", header = TRUE, row.names = 1)
mygroup <- read.table("/Users/shrimpx/NTs/MD-FC-PCA-g.csv",sep = ",", header = TRUE, row.names = 1)
dt <- scale(mydata , center=TRUE, scale = TRUE)
df <- decostand(mydata, "standardize", MARGIN = 1)
md <- t(df)

# 检查数据  
str(mydata)  
head(mydata)  

# 检查分组  
table(mygroup)

# 执行OPLS-DA分析  
df1_oplsda <- opls(md, factor(mygroup$Group), 
                   #predI = 2,
                   orthoI = 0)  # orthoI = 0为PLS-DA

#提取坐标值
data <- as.data.frame(df1_oplsda@scoreMN)
o1 <- df1_oplsda@orthoScoreMN[,1]
data$o1 <- o1
data$group = factor(mygroup$Group)
data$samples = rownames(data)
#提取解释度
x_lab <- df1_oplsda@modelDF[1, "R2X"] * 100

#绘图
p1 <- ggplot(data,aes(x=p1,y=p2,color=group))+#指定数据、X轴、Y轴，颜色
  theme_bw()+#主题设置
  geom_point(size=3)+#绘制点图并设定大小
  theme(panel.grid = element_blank())+
  geom_vline(xintercept = 0,lty="dashed",color="red")+
  geom_hline(yintercept = 0,lty="dashed",color="red")+#图中虚线
  #guides(color=guide_legend(title=NULL))+#去除图例标题
  labs(x=paste0("P1 (",x_lab,"%)"),
       y=paste0("to1"))+#将x、y轴标题改为贡献度
  stat_ellipse(data=data,
               geom = "polygon",level = 0.95,
               linetype = 2,size=0.5,
               aes(fill=group),
               alpha=0.2,
               show.legend = T)+
  scale_color_manual(values = col) +#点的颜色设置
  scale_fill_manual(values = c("#1597A5","#FFC24B"))+
  theme(axis.title.x=element_text(size=12),#修改X轴标题文本
        axis.title.y=element_text(size=12,angle=90),#修改y轴标题文本
        axis.text.y=element_text(size=10),#修改x轴刻度标签文本
        axis.text.x=element_text(size=10),#修改y轴刻度标签文本
        panel.grid=element_blank())#隐藏网格线

p1
#提取VIP
data_VIP <- df1_oplsda@vipVn
data_VIP_select <- data_VIP[data_VIP > 0.7] #阈值通常设为1
data_VIP_select <- cbind(mydata[names(data_VIP_select), ], data_VIP_select)
names(data_VIP_select)[322] <- "VIP"
#排序
data_VIP_select <- data_VIP_select[order(data_VIP_select$VIP, decreasing = TRUE), ]
data_VIP_select$G = rownames(data_VIP_select)
#棒棒糖图
p2 <- ggplot(data_VIP_select) +
  geom_segment(aes(x=G, xend=G, y=0, yend=VIP), color="grey",size=1.5,alpha=0.8) +
  geom_point( aes(x=G, y=VIP), size=4,color='red',alpha=0.8) +
  theme_prism(palette = "pearl",
              base_fontface = "plain", 
              base_family = "serif", 
              base_line_size = 0.8,
              axis_text_angle = 45) +
  theme(legend.position = "none") +
  xlab(NULL) +
  ylab(NULL) +
  scale_y_continuous(expand = c(0,0),limits = c(0,2.5))+
  ggtitle("Lollipop Chart")
p2
