#### helper functions ####
j.helper <- function(x, mean, tune){
  (((x - mean)/mean)^2)*
    pexp(dpois(x, lambda = mean), rate = 1/tune)*
    dpois(x, lambda = mean)
}

j.val <- function(mean, tune){
  sum(sapply(0:2^13, j.helper, mean = mean, tune = tune))
}

psi.helper <- function(x, mean, tune){
  (((x - mean)/mean)^1)*
    pexp(dpois(x, lambda = mean), rate = 1/tune)*
    dpois(x, lambda = mean)
}

psi.val <- function(mean, tune){
  sum(sapply(0:2^13, psi.helper, mean = mean, tune = tune))
}

k.helper <- function(x, mean, tune){
  (((x - mean)/mean)^2)*
    (pexp(dpois(x, lambda = mean), rate = 1/tune)^2)*
    dpois(x, lambda = mean)
}

k.val <- function(mean, tune){
  (sum(sapply(0:2^13, k.helper, mean = mean, tune = tune)) - 
    psi.val(mean, tune)^2)
}

avar.val <- function(mean, tune){
  k.val(mean, tune)/(j.val(mean,tune)^2)
}


#### weight functions####
mle.weight.base<-function(x){
  return(1) 
}
mle.weight<-function(x){
  return(sapply(x, mle.weight.base))
}

ewd.weight.base<-function(x, tune){
  pexp(x, rate=1/tune)
}
ewd.weight<-function(x, tune){
  return(sapply(x, ewd.weight.base, tune=tune))
}

dpd.weight.base<-function(x, tune){
  x^tune
}
dpd.weight<-function(x, tune){
  return(sapply(x, dpd.weight.base, tune=tune))
}

#### helper functions ####
u.base<-function(x, theta){return((x-theta))}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

#### estimating functions ####
mle.finder<-function(data){
  return(mean(data))
}

ewd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*ewd.weight(dpois(data, theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*ewd.weight(dpois(x, theta), tune=tune)*dpois(x, theta)
  }
  pop<-sum(sapply(seq(0, 2^13, 1), pop.helper, theta=theta, tune=tune))
  return((samp-pop))
}

ewd.finder<-function(data, tune){
  uniroot(ewd.finder.base, 
          interval=c(0.01, mean(data)), 
          data=data, 
          tune=tune)$root
}

dpd.finder.base<-function(theta, data, tune){
  samp<-mean(u(data, theta)*dpd.weight(dpois(data, theta), tune=tune))
  pop.helper<-function(x, theta, tune){
    u(x, theta)*dpd.weight(dpois(x, theta), tune=tune)*dpois(x, theta)
  }
  pop<-sum(sapply(seq(0, 2^13, 1), pop.helper, theta=theta, tune=tune))
  return((samp-pop))
}

dpd.finder<-function(data, tune){
  uniroot(dpd.finder.base, 
          interval=c(0.01, mean(data)), 
          data=data, 
          tune=tune)$root
}

data<-rep(c(0, 1, 2, 91), times=c(23, 7, 3, 1))

pilot <- dpd.finder(data, tune = 1)

tuner.finder <- function(data, tune){
  
  estim <- ewd.finder(data = data, 
                      tune = tune)
  
  sum((estim - pilot)^2) + avar.val(mean = estim, tune = tune)/length(data)
  
}

ewd.finder(data, 0.08)

round(dpois(c(0, 1, 2, 3, 5, 91), 
      lambda = dpd.finder(data, 0.75))*length(data), 3)


tune.vals <- sapply((1:100)/100, tuner.finder, data = data)

tune.vals <- as_tibble(cbind(tune.vals, (1:100)/100)) %>% 
  rename(MSE = tune.vals, 
         Tune = V2)

plotly::ggplotly(ggplot(data = tune.vals, aes(x = Tune, y = MSE)) + 
                   geom_point() + 
                   geom_line(group = 1))
