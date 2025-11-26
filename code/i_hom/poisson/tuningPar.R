data<-rep(c(0, 1, 2, 91), times=c(23, 7, 3, 1))

tune.avar.ewd.pois<-function(tune, lambda){
  k1.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        ewd.weight(dpois(x, lambda), tune))^2)*
      dpois(x, lambda)
  }
  
  k2.func<-function(x, tune, lambda){
    ((u(x, lambda)*
        ewd.weight(dpois(x, lambda), tune))^1)*
      dpois(x, lambda)
  }
  
  j.func<-function(x, tune, lambda){
    ((u(x, lambda)^2)*
       ewd.weight(dpois(x, lambda), tune))*
      dpois(x, lambda)
  }
  
  j<-sum(j.func(0:2^10, tune, lambda))
  k<-sum(k1.func(0:2^10, tune, lambda)) - (sum(k2.func(0:2^10, tune, lambda)))^2
  return(k/(j*j))
}

tuning.par.base.<-function(tune, data){
  pilot<-dpd.finder(data, 1)
  est<-ewd.finder(data, tune)
  bias.sq<-(pilot-est)^2
  var<-tune.avar.ewd.pois(tune, est)/length(data)
  return(0.5*bias.sq+0.5*var)
}

obj<-constrOptim(0.5, 
            tuning.par.base, 
            grad=NULL, 
            ui=c(1), 
            ci=c(1/10000), 
            data=data)

obj$par
obj$value

((dpd.finder(data, 0.9953098) - dpd.finder(data, 1))^2)*0.51 + 
  0.49*tune.avar.dpd.pois(0.9953098, dpd.finder(data, 0.9953098))/length(data)

((ewd.finder(data, 15.25952) - dpd.finder(data, 1))^2)*0.51 + 
  0.49*tune.avar.ewd.pois(15.25952, ewd.finder(data, 15.25952))/length(data)
