pois.dpd.base<-function(data, par, tune){
  beta<-par
  y<-data[1]
  x<-data[-1]
  
  mu<-exp(as.numeric(crossprod(x, beta)))
  
  samp<-(y - mu)*(dpois(y, mu)^tune)
  
  pop.helper.base<-function(y){
    (y - mu)*(dpois(y, mu)^tune)
  }
  
  pop.helper<-function(y){
    sapply(y, pop.helper.base)
  }
  
  pop<-sum(pop.helper(1:2^15))
  
  return(x*(pop-samp))
}

pois.dpd<-function(par, data, tune){
  apply(apply(data, 1, pois.dpd.base, par=par, tune=tune), 1, mean, na.rm=TRUE)
}

tune=0.1
nleqslv::nleqslv(x=c(1.988, -0.2375, 0.0858, 0.2308, 0.0069), 
                 pois.dpd, 
                 data=data, 
                 tune=tune)$x
  
rootSolve::multiroot(pois.dpd, 
                     start=c(1.988, -0.2375, 0.0858, 0.2308, 0.0069), 
                     data=data,
                     tune=tune)$root  
  
#   
# optim(c(1.988, -0.2375, 0.0858, 0.2308, 0.0069), 
#       pois.dpd, 
#       data=data, 
#       tune=0.5,
#       gr=NULL)$par
