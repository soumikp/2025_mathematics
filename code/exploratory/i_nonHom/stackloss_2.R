op<-cbind(c(as.numeric(coefficients(full)), sd(full$residuals)), op)


stargazer::stargazer(op)

mle<-op[,1]
mle.d<-op[,8]

set.seed(1000)

lts<-as.numeric(c(coefficients(robustbase::ltsReg(x=data[,c(3,4,5)], y=data[,1])), 
                  robustbase::ltsReg(x=data[,c(3,4,5)], y=data[,1])$scale))



lms<-as.vector(c(coefficients(MASS::lmsreg(data[,1]~data[,3]+data[,4]+data[,5])), 
                 MASS::lmsreg(data[,1]~data[,3]+data[,4]+data[,5])$scale[1]))

tab<-cbind(mle, 
           c(-38.7365976,   0.7992472,   1.1620837,  -0.3045419,   2.7327253),
           op2[,1], 
           op2[,3],
           op2[,6],
           lts, 
           lms,
           mle.d)

tab<-round(tab, 2)

colnames(tab)[c(2,3,4,5)]<-c("E(0.001)","E(0.01)","E(0.1)","E(1)")

stargazer::stargazer(tab)
