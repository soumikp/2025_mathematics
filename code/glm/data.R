data<-read.table("epilepsy.txt", header=TRUE)
data<-cbind(data$Y, rep(1, nrow(data)), data$Trt, data$Base, data$Age, data$Trt*data$Base)

100*summary(glm(Y~Trt+Base+Age+Trt:Base, data=data, family=poisson(link="log")))$coefficients[,2]

