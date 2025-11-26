b1.dpd.base<-function(x, tune){
  ifelse(tune==0, x*log(x) - x, (x^(1+tune) - x)/tune)
}
b1.dpd<-function(x, tune){
  sapply(x, b1.dpd.base, tune=tune)
}

b1.ewd.base<-function(x, tune){
  g<--digamma(1)
  ifelse(tune==0, 
         x*log(x) - x, 
         g*x - x - tune*exp(-x/tune) + x*log(x/tune) + x*expint::expint_E1(x/tune) + tune)
}
b1.ewd<-function(x, tune){
  sapply(x, b1.ewd.base, tune=tune)
}

fff<-function(x){
  return(3*x*x - 1 - 3 - x)
}