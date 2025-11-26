### dpd regression setup - Hertzsprung-Russel star-cluster data. 

## b.dpd function ##
b.dpd<-function(x, tune){
  h0<-function(x, tune){(x^(1+tune) - x)/tune}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h1(x, tune)
}

b.dash.dpd<-function(x, tune){
  h0<-function(x, tune){(((1+tune)*(x^(tune)) - 1)/tune)}
  h1<-function(x, tune){sapply(x, h0, tune=tune)}
  h1(x, tune)
}

## optim approach ##
dpd.div.helper<-function(data, 
                         par, 
                         tune){
  
  beta<-par[-length(par)]
  phi<-par[length(par)]
  
  mean<-as.numeric(crossprod(data[-1], beta))
  
  sample<-b.dash.dpd(dnorm((data[1] - mean)/exp(phi))/exp(phi), 
                     tune=tune)
  
  pop.helper<-function(x){
    (
      b.dash.dpd(dnorm((x - mean )/exp(phi))/exp(phi), 
                 tune=tune)*(dnorm((x - mean )/exp(phi))/exp(phi)) - b.dpd(dnorm((x - mean )/exp(phi))/exp(phi), 
                                                                           tune=tune)
    )
  }
  pop<-integrate(pop.helper, -1e+8, 1e+8)$value
  return((pop-sample))
}

dpd.div<-function(par, data, tune){
  mean(apply(data, 1, dpd.div.helper, par=par, tune=tune))
}

dpd.finder.base<-function(data, tune){
  optim(par=as.vector(c(as.vector(coefficients(robustbase::ltsReg(x=data[,-c(1, 2)], y=data[,1]))),
                        log(robustbase::ltsReg(x=data[,-c(1, 2)], y=data[,1])$scale))),
        gr=NULL,
        fn=dpd.div, 
        data=data,
        tune=tune)$par
}

dpd.finder<-function(data, tune){
  op<-dpd.finder.base(data, tune)
  return(c(op[-length(op)], exp(op[length(op)])))
}













### ewd regression setup - Hertzsprung-Russel star-cluster data. 

##### b.ewd function #####
b.ewd.base<-function(x, tune){
  g<--digamma(1)
  if(x==0){
    return (0)
  }else{
    return (g*x - x + tune - tune*exp(-x/tune) + x*log(x/tune) + x*expint::expint_E1(x/tune))
  }
}


b.ewd<-function(x, tune){
  return(sapply(x, b.ewd.base, tune=tune))
}


b.dash.ewd.base<-function(x, tune){
  g<--digamma(1)
  if(x==0){
    return (0)
  }else{
    return (g + log(x/tune) + expint::expint_E1(x/tune))
  }
}



b.dash.ewd<-function(x, tune){
  return(sapply(x, b.dash.ewd.base, tune=tune))
}


##### optim approach #####
ewd.div.helper<-function(data, 
                         par, 
                         tune){
  
  beta<-par[-length(par)]
  phi<-par[length(par)]
  
  mean<-as.numeric(crossprod(data[-1], beta))
  
  sample<-b.dash.ewd(dnorm(data[1], 
                           mean, 
                           exp(phi)), 
                     tune=tune)
  
  pop.helper<-function(x){
    (b.dash.ewd(dnorm(x, 
                      mean, 
                      exp(phi)), 
                tune=tune)*dnorm(x, 
                                 mean, 
                                 exp(phi)) - b.ewd(dnorm(x,
                                                         mean, 
                                                         exp(phi)), 
                                                   tune=tune))
  }
  pop<-integrate(pop.helper, -1e+8, 1e+8)$value
  return((pop-sample))
}

ewd.div<-function(par, data, tune){
  mean(apply(data, 1, ewd.div.helper, par=par, tune=tune))
}

ewd.finder.base<-function(data, tune){
  optim(par=as.vector(c(as.vector(coefficients(robustbase::ltsReg(x=data[,-c(1, 2)], y=data[,1]))),
                        log(robustbase::ltsReg(x=data[,-c(1, 2)], y=data[,1])$scale))),
        gr=NULL,
        fn=ewd.div, 
        data=data,
        tune=tune)$par
}

ewd.finder<-function(data, tune){
  op<-ewd.finder.base(data, tune)
  return(c(op[-length(op)], exp(op[length(op)])))
}



















require(robustbase)
require(tidyverse)

data("alcohol")

data <- as_tibble(alcohol) %>% 
  select(SAG, V, Mass, logSolubility)

data <- as.matrix(cbind(data[,4], 1, data[,-4]))



ewd.finder(data, 0.05)
dpd.finder(data, 0.05)
