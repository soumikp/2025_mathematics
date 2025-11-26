mse<-function(data, target){
  mean((data-target)^2)
}

#results.ewd<-NULL


#### simuations ####
n=100
r=1000
alpha=0.2
obs.times<-t(replicate(r, sample(c(rexp(n*(1-alpha), rate=5), 
                                   rexp(n*(alpha), rate=1.5)))))
cens.times<-t(replicate(r, rexp(n, rate = 5/4)))
times<-cbind(obs.times, cens.times)



data<-t(apply(times, 1, censoring.fn))
km.data<-apply(data, 1, kaplan.meier.mass)

ewd.estim<-cbind(unlist(lapply(km.data, mle.finder)), 
                 unlist(lapply(km.data, ewd.finder, tune=1/1024)),
                 unlist(lapply(km.data, ewd.finder, tune=1/256)),
                 unlist(lapply(km.data, ewd.finder, tune=1/64)), 
                 unlist(lapply(km.data, ewd.finder, tune=1/16)), 
                 unlist(lapply(km.data, ewd.finder, tune=1/4)), 
                 unlist(lapply(km.data, ewd.finder, tune=1)),
                 unlist(lapply(km.data, ewd.finder, tune=4)),
                 unlist(lapply(km.data, ewd.finder, tune=16)))

results.ewd<-cbind(results.ewd, 
                   round(n*apply(ewd.estim, 2, mse, target=5), 3))
beepr::beep()