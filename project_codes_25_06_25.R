covs_dpf=cbind(x1,x2,x3,x4,x5,x6,x7)
dim(covs_dpf)
length(DPF)
n=768
p_dpf=7
knn_reg_oi<-function(x,k)
{
distance_vec=c()
for(i in 1:n)
{
distance_vec[i]=sqrt(sum((x-covs_dpf[i,])^2))
}
NN_indices=sort.list(distance_vec)[1:k]
y_hat=mean(DPF[NN_indices])
y_hat
}

DPF_predicted=c()
for(i in 1:n)
{
DPF_predicted[i]=knn_reg_oi(covs_dpf[i,],20)
}
DPF_res=DPF-DPF_predicted
plot(DPF_predicted,DPF_res)
abline(h=0)
.........................

Logistic Regression Train and Test Split:

X_Class=cbind(Outcome,x1,x2,x3,x4,x5,x6,x7,DPF)
misclass_oi=c()
for(r in 1:100)
{
dt=sample(768,615,replace=FALSE)
train_X=X_Class[dt,]
test_X=X_Class[-dt,]
logistic_new<-glm(train_X[,1]~train_X[,2]+train_X[,3]+train_X[,4]+train_X[,5]+train_X[,6]+train_X[,7]+train_X[,8]+train_X[,9], family=binomial(link=logit))
predicted_class_test=c()
for(i in 1:153)
{
 ratio_prob_log=sum(logistic_new$coef*c(1,test_X[i,2:9]))
 if(ratio_prob_log>0)
{
 predicted_class_test[i]=1
 }
 else
 {
 predicted_class_test[i]=0
 }
}
misclass_oi[r]=1-(table(predicted_class_test+test_X[,1])[2]/153)
}
mean(misclass_oi)
[1] 0.7705882

KNN classification

knn_class_oi<-function(X_train,x,k)
{
n_train=dim(X_train)[1]
p=dim(X_train)[2]
classes=X_train[,1]
distance_vec=c()
for(i in 1:n_train)
{
distance_vec[i]=sqrt(sum((x-X_train[i,2:p])^2))
}
NN_indices=sort.list(distance_vec)[1:k]
class_hat=0
if(sum(classes[NN_indices])/length(NN_indices)>0.5)
{
class_hat=1
}
class_hat
}

k=19
X_Class=cbind(Outcome,x1,x2,x3,x4,x5,x6,x7,DPF)
misclass_oi=c()
for(r in 1:100)
{
dt=sample(768,615,replace=FALSE)
train_X=X_Class[dt,]
test_X=X_Class[-dt,]
predicted_class_test=c()
for(i in 1:153)
{
predicted_class_test[i]=knn_class_oi(train_X,test_X[i,2:p],k)
}
misclass_oi[r]=1-(table(predicted_class_test+test_X[,1])[2]/153)
print(r)
}
mean(misclass_oi)
[1] 0.6495425

library(class)
X_Class=cbind(Outcome,x1,x2,x3,x4,x5,x6,x7,DPF)
misclass_oi=c()
for(r in 1:100)
{
dt=sample(768,615,replace=FALSE)
train_X=X_Class[dt,]
test_X=X_Class[-dt,]
classifier_knn=knn(train=train_X,test=test_X,cl=train_X[,1],k=19)

misclass_oi[r]=1-mean(classifier_knn!=test_cl$Outcome)
print(r)
}
mean(misclass_oi)
