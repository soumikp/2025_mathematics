pois.dpd.base<-function(data, par, tune){
  beta<-par
  y<-data[1]
  x<-data[-1]
  
  mu<-exp(as.numeric(crossprod(x, beta)))
  
  pop.helper.base<-function(y){
    (dpois(y, mu))^(1+tune)
  }
  
  pop.helper<-function(y){
    sapply(y, pop.helper.base)
  }
  
  pop<-sum(pop.helper(1:2^20))
  
  samp<-(1+1/tune)*(dpois(y, mu)^tune)
  
  (pop-samp)
}

pois.dpd<-function(par, data, tune){
  mean(apply(data, 1, pois.dpd.base, par=par, tune=tune))
}

pois.dpd.finder<-function(data, tune){
  optim()
}