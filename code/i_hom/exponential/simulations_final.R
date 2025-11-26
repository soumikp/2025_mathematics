set.seed(10000)
data<-t(replicate(2000, rexp(200, rate=1/5)))

beta=(1/128)
alpha=ewd.link.dpd(beta, 5)


dpd<-apply(data, 1, dpd.finder, tune=alpha)
ewd<-apply(data, 1, ewd.finder, tune=beta)
mle<-apply(data, 1, mean)
 
round(var(mle)/var(dpd), 3)
round(var(mle)/var(ewd), 3)

results.ewd<-cbind(results.ewd[,7], results.ewd[,-7])
