# # (1-\epsilon)N(0, 1) + \epsilon N(0, \sigma^2)
# 
# #estimation part
ewd.weight.base<-function(x, tune){return(1-exp(-x/tune))}
ewd.weight<-function(x, tune){return(sapply(x, ewd.weight.base, tune=tune))}

dpd.weight.base<-function(x, tune){return(x^tune)}
dpd.weight<-function(x, tune){return(sapply(x, dpd.weight.base, tune=tune))}

mle.weight.base<-function(x){return(1)}
mle.weight<-function(x){return(sapply(x, mle.weight.base))}

u.base<-function(x, theta){return((x^2 - theta^2)/(theta^3))}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

f.base<-function(x, theta){return(dnorm(x, mean=0, sd=theta))}
f<-function(x, theta){return(sapply(x, f.base, theta=theta))}

ewd.finder.base<-function(theta, data, tune){return((mean(u(data, theta)*
                                                               ewd.weight(f(data, theta), tune=tune)) -
                                                          integrate(function(x) u(x, theta)*ewd.weight(f(x, theta), tune=tune)*f(x, theta), -Inf, Inf)$value 
                                                        ))}
ewd.finder<-function(data, tune){
  return(uniroot(ewd.finder.base,
                 interval=c(sd(as.vector(data)) -2, sd(as.vector(data)) +2),
                 data=data,
                 tune=tune
  )$root)}

dpd.finder.base<-function(theta, data, tune){return((mean(u(data, theta)*
                                                               dpd.weight(dnorm(data, 0, theta), tune=tune)) -
                                                          integrate(function(x) u(x, theta)*dpd.weight(dnorm(x, 0, theta), tune=tune)*dnorm(x, 0, theta), -Inf, Inf)$value 
))}
dpd.finder<-function(data, tune){
  return(uniroot(dpd.finder.base,
                 interval=c(sd(as.vector(data)) -2, sd(as.vector(data)) +2),
                 data=data,
                 tune=tune
  )$root)}

mle.finder<-function(data){return(sd(data))}

#avar part
tune.avar.dpd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dnorm(x, 0, theta), tune=tune))^2)*dnorm(x, 0, theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*dpd.weight(dnorm(x, 0, theta), tune=tune))^1)*dnorm(x, 0, theta)
  }

    j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*dpd.weight(dnorm(x, 0, theta), tune=tune))*dnorm(x, 0, theta)
  }

  j<-integrate(j.func, tune=tune, theta=theta, -Inf, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, -Inf, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, -Inf, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

tune.avar.ewd<-function(tune, theta){
  k1.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dnorm(x, 0, theta), tune=tune))^2)*dnorm(x, 0, theta)
  }
  k2.func<-function(x, tune, theta){
    ((u(x, theta)*ewd.weight(dnorm(x, 0, theta), tune=tune))^1)*dnorm(x, 0, theta)
  }

  j.func<-function(x, tune, theta){
    ((u(x, theta)^2)*ewd.weight(dnorm(x, 0, theta), tune=tune))*dnorm(x, 0, theta)
  }

  j<-integrate(j.func, tune=tune, theta=theta, -Inf, Inf)$value
  k1<-integrate(k1.func, tune=tune, theta=theta, -Inf, Inf)$value
  k2<-integrate(k2.func, tune=tune, theta=theta, -Inf, Inf)$value
  k<-k1-k2^2
  return(k/(j*j))
}

ewd.dpd.link<-function(ewd.tune){
  est.fn<-function(x){
    0.5/tune.avar.ewd(ewd.tune, 1) - 0.5/tune.avar.dpd(x, 1)
  }
  return(rootSolve::multiroot(est.fn,
                              start=0.5)$root)
}

data.gen<-function(n, r, alpha, sd.1, sd.2){
  return(t(replicate(r, 
                     sample(c(rnorm(n*(1-alpha), 0, sd.1), 
                              rnorm(n*(alpha), 0, sd.2))))))
}

mse<-function(data, target){
  mean((data-target)^2)
}



















n=100
nrep=1000

sd=0.1

data<-t(replicate(nrep, c(rnorm(0.8*n, 0, sd), rnorm(0.2*n, 0, sd/10))))

mle<-apply(data, 1, sd)
n*mean((mle/sd-1)^2)

ewd<-apply(data, 1, ewd.finder, tune=0.01, start=0.05)
n*mean((ewd/sd-1)^2)
dpd<-apply(data, 1, dpd.finder, tune=ewd.dpd.link(0.01), start=0.05)
n*mean((ewd/sd-1)^2)

dpd<-apply(data, 1, dpd.finder, tune=0.05, start=0.05)
n*mean((dpd/sd-1)^2)
ewd<-apply(data, 1, dpd.finder, tune=dpd.ewd.link(0.05), start=0.05)
n*mean((ewd/sd-1)^2)











beta<-2^seq(-10, 2)
round(beta, 3)
round(0.5/sapply(beta, tune.avar.ewd, theta=1), 3)
round(0.5/sapply(beta, tune.avar.dpd, theta=1), 3)

round(sapply(c(1/16, 1/4, 1, 4, 16), dpd.ewd.link), 4)

