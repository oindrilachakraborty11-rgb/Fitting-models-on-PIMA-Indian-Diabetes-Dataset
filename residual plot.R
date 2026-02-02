data=read.csv("C:\\Users\\OINDRILA CHAKRABORTY\\Desktop\\diabetes_data.csv")
data
%library(readxl)
%data=read_excel("C:\\Users\\OINDRILA CHAKRABORTY\\Desktop\\diabetes_data.xlsx")
%data
qplot()
cor()
data=as.matrix(read.csv("C:\\Users\\OINDRILA CHAKRABORTY\\Desktop\\diabetes_data.csv"))
DATA=data.frame(data)
names(DATA)=c("x1","x2","x3","x4","x5","x6","x7","x8","y")
#specify split
split <- sample.split(DATA, SplitRatio = 0.8)
#create training set
train_reg <- subset(DATA, split=="TRUE")
#create test set
test_reg <- subset(DATA, split=="FALSE")
#MLR
model1<-lm(y~x1+x2+x3+x4+x5+x6+x7,data=train_reg)
summary(model1)

data=read.csv("C:\\Users\\OINDRILA CHAKRABORTY\\Desktop\\diabetes_data.csv")
data
dim(data)
head(data)
DPF=data[,7]
DPF
x1=data[,1]
> x2=data[,2]
> x3=data[,3]
> x4=data[,4]
> x5=data[,5]
> x6=data[,6]
> x7=data[,8]
> model_1<-lm(y~x1+x2+x3+x4+x5+x6+x7)
length(y)
[1] 4
> length(x1)
[1] 768
> model_1<-lm(DPF~x1+x2+x3+x4+x5+x6+x7)
> summary(model_1)
> head(data)
plot(x5)
> model_2<-lm(DPF~x1+x2+x3+x4+x6+x7)
> summary(model_2)
head(data)
cor(cbind(x1,x2,x3,x4,x5,x6,x7))
cor(DPF,x1)
[1] -0.03352267
> cor(DPF,x2)
[1] 0.1373373
> cor(DPF,x3)
[1] 0.04126495
> cor(DPF,x6)
[1] 0.140647
> cor(DPF,x8)
> cor(DPF,x7)
[1] 0.03356131
> cor(DPF,x7)
[1] 0.03356131

library(corrplot)

