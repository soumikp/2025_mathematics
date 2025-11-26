##### j matrix ####
j.block1.helper <- function(y, 
                     data, 
                     parm, 
                     tune){
  
  mean = as.numeric(t(data)%*%parm[-length(parm)])
  sd = parm[length(parm)]
  
  (((y - mean)/(sd^2))^2)*
    pexp(dnorm(y, mean, sd), rate = 1/tune)*
    dnorm(y, mean, sd)
}

j.block2.helper <- function(y, 
                            data, 
                            parm, 
                            tune){
  
  mean = as.numeric(t(data)%*%parm[-length(parm)])
  sd = parm[length(parm)]
  
  ((((y - mean)^2 - sd^2)/sd^3)^2)*
    pexp(dnorm(y, mean, sd), rate = 1/tune)*
    dnorm(y, mean, sd)
  
}

j.block1.base <- function(data,
                     parm, 
                     tune){
  data%*%t(data)*integrate(j.block1.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -1e+8, 
            upper = 1e+8)$value
}

j.block2.base <- function(data,
                          parm, 
                          tune){
  integrate(j.block2.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -1e+8, 
            upper = 1e+8)$value
}




j <- function(data, 
                     parm, 
                     tune){
  j.mat <- matrix(0, 
                  nrow = (ncol(data) + 1), 
                  ncol = (ncol(data) + 1))
  
  for(i in 1:nrow(data)){
    temp <- rbind(cbind(j.block1.base(data[i,], 
                                   parm = parm, 
                                   tune = tune), 
                                 0), 
                           0)
    
    temp[nrow(temp), ncol(temp)] <- j.block2.base(data[i,], 
                                                  parm = parm, 
                                                  tune = tune)
    j.mat <- j.mat + temp
    }
  j.mat/nrow(data)
}


#### psi vector ####
psi.helper <- function(y, 
                     data, 
                     parm, 
                     tune){
  mean = as.numeric(t(data)%*%parm[-length(parm)])
  sd = parm[length(parm)]
  
  (((y - mean)^2 - sd^2)/sd^3)*
    pexp(dnorm(y, mean, sd), rate = 1/tune)*
    dnorm(y, mean, sd)
}

psi.base <- function(data, 
                     parm, 
                     tune){
  integrate(psi.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -1e+8, 
            upper = 1e+8)$value
}

psi <- function(data, parm, tune){
  psi.mat <- matrix(0, 
                    ncol = ncol(data) + 1, 
                    nrow = ncol(data) + 1)
  
  for(i in 1:nrow(data)){
    temp <- psi.base(data = data[i,], 
                     parm = parm, 
                     tune = tune)^2
    
    psi.mat[nrow(psi.mat), ncol(psi.mat)] <- psi.mat[nrow(psi.mat), ncol(psi.mat)] + temp
  }
  psi.mat/nrow(data)
}
#psi(data, parm, tune)


##### k matrix ####
k.block1.helper <- function(y, 
                            data, 
                            parm, 
                            tune){
  
  mean = as.numeric(t(data)%*%parm[-length(parm)])
  sd = parm[length(parm)]
  
  (((y - mean)/(sd^2))^2)*
    (pexp(dnorm(y, mean, sd), rate = 1/tune)^2)*
    dnorm(y, mean, sd)
}

k.block2.helper <- function(y, 
                            data, 
                            parm, 
                            tune){
  
  mean = as.numeric(t(data)%*%parm[-length(parm)])
  sd = parm[length(parm)]
  
  ((((y - mean)^2 - sd^2)/sd^3)^2)*
    (pexp(dnorm(y, mean, sd), rate = 1/tune)^2)*
    dnorm(y, mean, sd)
  
}

k.block1.base <- function(data,
                          parm, 
                          tune){
  data%*%t(data)*integrate(k.block1.helper, 
                           data = data, 
                           parm = parm, 
                           tune = tune, 
                           lower = -1e+8, 
                           upper = 1e+8)$value
}

k.block2.base <- function(data,
                          parm, 
                          tune){
  integrate(k.block2.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -1e+8, 
            upper = 1e+8)$value
}




k <- function(data, 
              parm, 
              tune){
  k.mat <- matrix(0, 
                  nrow = (ncol(data) + 1), 
                  ncol = (ncol(data) + 1))
  
  for(i in 1:nrow(data)){
    temp <- rbind(cbind(k.block1.base(data[i,], 
                                      parm = parm, 
                                      tune = tune), 
                        0), 
                  0)
    
    temp[nrow(temp), ncol(temp)] <- k.block2.base(data[i,], 
                                                  parm = parm, 
                                                  tune = tune)
    k.mat <- k.mat + temp
  }
  k.mat/nrow(data) - psi(data, 
                         parm, 
                         tune)
}
#### avar mat ####
avar.mat <- function(data, 
                     parm, 
                     tune){
  solve(j(data, parm, tune))%*%
    k(data, parm, tune)%*%
    solve(j(data, parm, tune))
}








#### ewd finder functions #####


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
##### dpd finder functions ####
##### b.dpd function #####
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

##### optim approach #####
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
  pop<-integrate(pop.helper, -1e+06, +1e+06)$value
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







####### data clean #######

require(tidyverse)
require(foreign)
data <- as_tibble(read.dta("https://stats.idre.ucla.edu/stat/data/crime.dta")) %>% 
  select(crime, pctmetro, pcths, pctwhite)

data <- as.matrix(data)
data <- cbind(data[,1], 1, data[,-1])

pilot <- dpd.finder(data, 0.5)

mse <- function(data, 
                tune){
  estim <- ewd.finder(data, 0.01)
  
  sum((estim - pilot)^2) + 
    avar.mat(data = data[,-1], 
             parm = estim, 
             tune = tune)/nrow(data)
}

avar.mat(data[,-1], estim, 0.01)
