u.base<-function(x, lambda){
  return((x-lambda))
}
u<-function(x, lambda){
  return(sapply(x, u.base, lambda=lambda))
}

f.base<-function(x, lambda){
  return(dexp(x, rate=1/lambda))
}
f<-function(x, lambda){
  return(sapply(x, f.base, lambda=lambda))
}

ewd.weight.base<-function(x, tune){
  return(1-exp(-x/tune))
}
ewd.weight<-function(x, tune){
  return(sapply(x, ewd.weight.base, tune=tune))
}

dpd.weight.base<-function(x, tune){
  return(x^tune)
}
dpd.weight<-function(x, tune){
  return(sapply(x, dpd.weight.base, tune=tune))
}

model.exp.ewd<-function(x, data, tune){
  c1.samp<-mean((u(data, x))*ewd.weight(f(data, x), tune=tune))
  c1.pop.helper<-function(t, x, tune){return(u(t,x)*ewd.weight(f(t,x), tune=tune)*f(t,x))}
  c1.pop<-integrate(c1.pop.helper, 0.0001, Inf, x=x, tune=tune)$value
  return((c1.samp-c1.pop))
}

estim.exp.ewd<-function(data, tune, start){
  rootSolve::multiroot(model.exp.ewd, 
                       data=data, 
                       tune=tune, 
                       start=start)$root
}

model.exp.dpd<-function(x, data, tune){
  c1.samp<-mean((u(data, x))*dpd.weight(f(data, x), tune=tune))
  c1.pop.helper<-function(t, x, tune){return(u(t,x)*dpd.weight(f(t,x), tune=tune)*f(t,x))}
  c1.pop<-integrate(c1.pop.helper, 0.0001, Inf, x=x, tune=tune)$value
  return((c1.samp-c1.pop))
}

estim.exp.dpd<-function(data, tune, start){
  rootSolve::multiroot(model.exp.dpd, 
           data=data, 
           tune=tune, 
           start=start)$root
}
