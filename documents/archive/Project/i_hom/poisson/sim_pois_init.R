ewd.weight.base<-function(x, tune){return(1-exp(-x/tune))}
ewd.weight<-function(x, tune){return(sapply(x, ewd.weight.base, tune=tune))}

dpd.weight.base<-function(x, tune){return(x^tune)}
dpd.weight<-function(x, tune){return(sapply(x, dpd.weight.base, tune=tune))}


model.pois.ewd<-function(x, data, tune){
  c1.samp<-mean(((data-x)/(x))*ewd.weight(dpois(data, x), tune=tune))
  c1.pop.helper<-function(t, x, tune){return(((t-x)/(x))*ewd.weight(dpois(t, x), tune=tune)*dpois(t, x))}
  c1.pop<-sum(c1.pop.helper(0:2^15, x, tune))
  return(c1.samp-c1.pop)
}

estim.pois.ewd<-function(data, tune){
  return(uniroot(model.pois.ewd, 
                  data=data, 
                  tune=tune,
                  lower=0.1,
                  upper=0.6)$root)
}

model.pois.dpd<-function(x, data, tune){
  c1.samp<-mean(((data-x)/(x))*dpd.weight(dpois(data, x), tune=tune))
  c1.pop.helper<-function(t, x, tune){return(((t-x)/(x))*dpd.weight(dpois(t, x), tune=tune)*dpois(t, x))}
  c1.pop<-sum(c1.pop.helper(0:2^13, x, tune))
  return(c1.samp-c1.pop)
}

estim.pois.dpd<-function(data, tune){
  return(uniroot(model.pois.dpd, 
                 data=data, 
                 tune=tune,
                 lower=0.1,
                 upper=0.6)$root)
}


data<-rep(c(0, 1, 2, 91), c(23, 7,3, 1))

n=100
nrep=1000

data<-t(replicate(nrep, rpois(n, 10)))

round(sapply(c(0.01, 0.02, 0.05, 0.10, 0.25, 0.50, 1.00), 
       estim.pois.dpd, 
       data=data), 3)




mle<-(apply(data, 1, mean))
mean(mle)
10/(n*var(mle))

dpd<-(apply(data, 1, estim.pois.dpd, tune=0.25))
mean(dpd)
10/(n*var(dpd))




