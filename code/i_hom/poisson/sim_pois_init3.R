tune.avar.dpd.pois<-function(tune, lambda){
  k1.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        dpd.weight(dpois(x, lambda), tune))^2)*
      dpois(x, lambda)
  }
  
  k2.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        dpd.weight(dpois(x, lambda), tune))^1)*
      dpois(x, lambda)
  }
  
  j.func<-function(x, tune, lambda){
    ((u(x, lambda)^2)*
       dpd.weight(dpois(x, lambda), tune))*
      dpois(x, lambda)
  }
  
  j<-sum(j.func(0:2^15, tune, lambda))
  k<-sum(k1.func(0:2^15, tune, lambda)) - (sum(k2.func(0:2^15, tune, lambda)))^2
  return(k/(j*j))
}

