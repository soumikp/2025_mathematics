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
u.base<-function(x, theta){return(theta-x)}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, theta, 1))}
f<-function(x, theta){return(sapply(x, f.base, theta=theta))}

mse<-function(data, target){
  mean((data-target)^2)
}


#### estimating functions ####
mle.finder<-function(data){
  return(mean(data))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*ewd.weight(dnorm(data, theta, 1), tune=tune))
  return((samp))
}

ewd.finder<-function(data, tune){
  rootSolve::multiroot(ewd.finder.base, 
                       start=mean(data), 
                       data=data, 
                       tune=tune)$root
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dnorm(data, theta, 1), tune=tune))
  return((samp))
}

dpd.finder<-function(data, tune){
  uniroot(dpd.finder.base, 
          interval = c(-2, 2), 
          data=data, 
          tune=tune)$root
}



## find avar of DPD for given tuning parameter
## for normal mean estimation with known variance = 1. 
tune.avar.ewd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(pexp(dnorm(x), rate=1/k)^2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(pexp(dnorm(x), rate=1/k))*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

## find avar of DPD for given tuning parameter
## for normal mean estimation with known variance = 1. 
tune.avar.dpd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(dnorm(x)^k)^(2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(dnorm(x)^k)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}


## given beta, find alpha such that AVAR(DPD(alpha)) = AVAR(EWD(beta))
## for normal mean estimation with known variance = 1. 
ewd.link.dpd<-function(ewd.tune){
  helper<-function(tune, ewd.tune){
    tune.avar.dpd(tune) - tune.avar.ewd(ewd.tune)
  }
  return(rootSolve::multiroot(helper, 
                              start=runif(1), 
                              ewd.tune=ewd.tune)$root)
}



### simulations ####
data.gen<-function(cont.mean, cont.prop, n){
  true<-rnorm(n, 0, 1)
  cont<-rnorm(n, cont.mean, 1)
  indicator<-rbinom(n, 1, cont.prop)
  return(indicator*cont + (1-indicator)*true)
}

results.ewd <- NULL
results.dpd <- NULL
table <- NULL

set.seed(1000)


#### for eps = 0, mu = 3 ####
cont.mean=3
alpha=0.0
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))



#### for eps = 0.05, mu = 3 ####
cont.mean=3
alpha=0.05
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))


#### for eps = 0.1, mu = 3 ####
cont.mean=3
alpha=0.1
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))

#### for eps = 0.2, mu = 3 ####
cont.mean=3
alpha=0.2
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))


















#### for eps = 0.05, mu = 5 ####
cont.mean=5
alpha=0.05
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))


#### for eps = 0.1, mu = 5 ####
cont.mean=5
alpha=0.1
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))

#### for eps = 0.2, mu = 5 ####
cont.mean=5
alpha=0.2
r=2000
n=200
data <- t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)

results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
  apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
  apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))



















###### neatness ####
table<-round(rbind(results.ewd[1,]/results.ewd[1,],
                   results.ewd[1,]/results.dpd[1,],
                   results.ewd[1,]/results.ewd[2,],
                   results.ewd[1,]/results.dpd[2,],
                   results.ewd[1,]/results.ewd[3,],
                   results.ewd[1,]/results.dpd[3,],
                   results.ewd[1,]/results.ewd[4,],
                   results.ewd[1,]/results.dpd[4,],
                   results.ewd[1,]/results.ewd[5,],
                   results.ewd[1,]/results.dpd[5,],
                   results.ewd[1,]/results.ewd[6,],
                   results.ewd[1,]/results.dpd[6,]), 3)

rownames(table)<-c("MLE", "D(0.05)", "E(0.001)",
                   "D(0.1)", "E(0.004)",
                   "D(0.43)", "E(0.063)",
                   "D(0.74)", "E(0.25)",
                   "D(0.98)", "E(4)",
                   "$L_2$")

table