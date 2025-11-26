library(MASS)
rlm_mod <- rlm(stack.loss ~ ., stackloss, psi = psi.bisquare)  # robust reg model
summary(rlm_mod)

lm_mod<-lm(stack.loss ~ ., stackloss)
summary(lm_mod)

interim<-cbind(stackloss, rlm_mod$w)
interim[order(interim[,5]), ]

clean.data<-stackloss[-c(4, 21),]

clean.model<-rlm(stack.loss~., clean.data)

data<-cbind(stackloss[,4], rep(1, nrow(stackloss)), stackloss[,1], stackloss[,2], stackloss[,3])




op<-rbind(c(-39.5058765,   0.7519159,   1.1359091,  -0.1431006,   2.8500769), 
          c(-38.9495608,   0.8508730,   0.8931746,  -0.1577276,   2.5251548), 
          dpd.finder(data, 0.5),
          dpd.finder(data, 0.75),
          dpd.finder(data, 0.9),
          dpd.finder(data, 1))
op<-rbind(as.numeric(c(coefficients(clean.model), sd(clean.model$residuals))), 
          op)
rownames(op)<-c("MLE+D", "D(0.1)", "D(0.25)", "D(0.5)", "D(0.75)", "D(0.9)", "L2")
t(op)

op2<-rbind(ewd.finder(data, 0.01),
           c(-37.91234619,   0.83785669,   0.46351615,  -0.06200064,   0.92128059),
           ewd.finder(data, 0.1),
           ewd.finder(data, 0.25),
           ewd.finder(data, 0.50))
rownames(op2)<-c("E(0.01)","E(0.05)","E(0.1)","E(0.25)","E(0.5)")
t(op2)