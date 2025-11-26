#### weight functions####
mle.weight.base<-function(x){
  return(1) 
}
mle.weight<-function(x){
  return(sapply(x, mle.weight.base))
}

ewd.weight.base<-function(x, tune){
  pexp(x, rate=1/tune)
}
ewd.weight<-function(x, tune){
  return(sapply(x, ewd.weight.base, tune=tune))
}

dpd.weight.base<-function(x, tune){
  x^tune
}
dpd.weight<-function(x, tune){
  return(sapply(x, dpd.weight.base, tune=tune))
}
#### helper functions ####
u.base<-function(x, theta){return((x-theta))}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

#### estimating functions ####
mle.finder<-function(data){
  return(mean(data))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*ewd.weight(dexp(data, rate=1/theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*ewd.weight(dexp(x, rate=1/theta), tune=tune)*dexp(x, rate=1/theta)
  }
  pop<-integrate(pop.helper, 0, Inf, theta=theta, tune=tune)$value
  return(abs(samp-pop))
}

ewd.finder<-function(data, tune){
  optimize(ewd.finder.base,
           interval=c(0.1, 9), 
           data=data, 
           tune=tune)$minimum
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dexp(data, rate=1/theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*dpd.weight(dexp(x, rate=1/theta), tune=tune)*dexp(x, rate=1/theta)
  }
  pop<-integrate(pop.helper, 0, Inf, theta=theta, tune=tune)$value
  return((samp-pop))
}

dpd.finder<-function(data, tune){
  uniroot(dpd.finder.base, 
          interval=c(0.1, 9), 
          data=data, 
          tune=tune)$root
}
#### avar part ####
tune.avar.dpd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dexp(x, rate=1/theta), tune=tune))^2)*dexp(x, rate=1/theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dexp(x, rate=1/theta), tune=tune))^1)*dexp(x, rate=1/theta)
  }
  
  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*dpd.weight(dexp(x, rate=1/theta), tune=tune))*dexp(x, rate=1/theta)
  }
  
  j<-integrate(j.func, tune=tune, theta=theta, 0, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, 0, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, 0, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

tune.avar.ewd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dexp(x, rate=1/theta), tune=tune))^2)*dexp(x, rate=1/theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dexp(x, rate=1/theta), tune=tune))^1)*dexp(x, rate=1/theta)
  }
  
  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*ewd.weight(dexp(x, rate=1/theta), tune=tune))*dexp(x, rate=1/theta)
  }
  
  j<-integrate(j.func, tune=tune, theta=theta, 0, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, 0, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, 0, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

ewd.link.dpd<-function(ewd.tune, theta){
  est.fn<-function(x){
    abs(tune.avar.ewd(ewd.tune, theta)/tune.avar.dpd(x, theta) - 1)
  }
  return(optimise(est.fn, c(0.000001, 1))$minimum)
}

mse<-function(data, target){
  mean((data-target)^2)
}

data.gen<-function(n, cont.mean, cont.prop){
  true<-rexp(n, rate=1)
  cont<-rexp(n, rate=1/cont.mean)
  indicator<-rbinom(n, 1, cont.prop)
  
  return((1-indicator)*true + indicator*cont)
}

#### setup ####

results.ewd<-NULL
results.dpd<-NULL



#### a = 0.0, t=3 ####
alpha=0.0
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))



#### a = 0.05, t=3 ####
alpha=0.05
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))



#### a = 0.10, t=3 ####
alpha=0.10
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))
#### a = 0.20, t=3 ####
alpha=0.20
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=3, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))

#### a = 0.05, t=5 ####
alpha=0.05
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=5, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))



#### a = 0.10, t=5 ####
alpha=0.10
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=5, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))
#### a = 0.20, t=5 ####
alpha=0.20
r=2000
n=200
set.seed(1000)
data<-t(replicate(r, data.gen(n, cont.mean=5, cont.prop=alpha)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 #apply(data, 1, ewd.finder, tune=1/1024), 
                 apply(data, 1, ewd.finder, tune=1/256), 
                 #apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 #apply(data, 1, ewd.finder, tune=1/2),  
                 apply(data, 1, ewd.finder, tune=1),  
                 #apply(data, 1, ewd.finder, tune=4))  
                 apply(data, 1, ewd.finder, tune=16))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16, 1)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/2)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1, 1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(16, 1)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))


#### display results ####
table<-round(rbind(results.ewd[1,]/results.ewd[1,],
                   results.ewd[1,]/results.dpd[1,],
                   results.ewd[1,]/results.ewd[2,],
                   results.ewd[1,]/results.dpd[2,],
                   results.ewd[1,]/results.ewd[3,],
                   results.ewd[1,]/results.dpd[3,],
                   results.ewd[1,]/results.ewd[4,],
                   results.ewd[1,]/results.dpd[4,],
                   results.ewd[1,]/results.ewd[5,],
                   results.ewd[1,]/results.dpd[5,]),3)
table

beepr::beep(1)



rownames(table)<-c("MLE",
                   "D(0.153)", "E(0.004)", 
                   "D(0.440)", "E(0.063)",
                   "D(0.844)", "E(1.000)",
                   "D(0.989)", "E(16.00)", 
                   "L2")