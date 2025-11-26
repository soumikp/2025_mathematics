#### estimating functions ####

ewd.weight.base<-function(x, tune){return(1-exp(-x/tune))}
ewd.weight<-function(x, tune){return(sapply(x, ewd.weight.base, tune=tune))}

dpd.weight.base<-function(x, tune){return(x^tune)}
dpd.weight<-function(x, tune){return(sapply(x, dpd.weight.base, tune=tune))}

mle.weight.base<-function(x){return(1)}
mle.weight<-function(x){return(sapply(x, mle.weight.base))}

u.base<-function(x, theta){return(theta-x)}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}

ewd.finder.base<-function(theta, data, tune){return(abs(mean(u(data, theta)*ewd.weight(dnorm(data, theta, 1), tune=tune))))}
ewd.finder<-function(data, tune){
  return(optimise(ewd.finder.base, 
                  data=data, 
                  tune=tune, 
                  lower=-2, 
                  upper=2)$minimum)}

dpd.finder.base<-function(theta, data, tune){return(abs(mean(u(data, theta)*dpd.weight(dnorm(data, theta, 1), tune=tune))))}
dpd.finder<-function(data, tune){
  return(optimise(dpd.finder.base, 
                  data=data, 
                  tune=tune, 
                  lower=-2, 
                  upper=2)$minimum)}

mle.finder<-function(data){return(mean(data))}



#### other helper functions ####
tune.avar.ewd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(1-exp(-dnorm(x)/k))^(2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

tune.avar.dpd<-function(tune){
  k.func<-function(x, k){
    (x^2)*(dnorm(x)^k)^(2)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j.func<-function(x, k){
    (x^2)*(dnorm(x)^k)*dnorm(x)
    #(x^2)*dnorm(x)
  }
  
  j<-integrate(j.func, k=tune, -Inf, Inf)$value
  k<-integrate(k.func, k=tune, -Inf, Inf)$value
  return(k/(j*j))
}

dpd.ewd.link<-function(ewd.tune){
  tune.avar.ewd<-function(tune){
    k.func<-function(x, k){
      (x^2)*(1-exp(-dnorm(x)/k))^(2)*dnorm(x)
      #(x^2)*dnorm(x)
    }
    
    j.func<-function(x, k){
      (x^2)*(1-exp(-dnorm(x)/k))*dnorm(x)
      #(x^2)*dnorm(x)
    }
    
    j<-integrate(j.func, k=tune, -Inf, Inf)$value
    k<-integrate(k.func, k=tune, -Inf, Inf)$value
    return(k/(j*j))
  }
  
  ewd.var<-tune.avar.ewd(ewd.tune)
  
  tune.avar.dpd<-function(tune){return((1+(tune^2)/(1+2*tune))^1.5)}
  
  best.fit.tune<-function(tune){return(abs(tune.avar.dpd(tune) - ewd.var))}
  
  alpha<-seq(0, 1, 0.00001)
  alpha.fits<-sapply(alpha, best.fit.tune)
  
  return(alpha[which.min(alpha.fits)])
}



#### simulations ####
data.gen<-function(n, r, alpha, mu.1, mu.2){
  return(t(replicate(r, 
                     sample(c(rnorm(n*(1-alpha), mu.1, 1), 
                              rnorm(n*(alpha), mu.2, 1))))))
}

set.seed(195)
data<-data.gen(100, 1000, 0.0, 0, 5)

tune=1/16
round(c(150*mean(apply(data,1,  mle.finder)^2),
        150*mean(apply(data,1,  dpd.finder, dpd.ewd.link(tune))^2),
        150*mean(apply(data,1,  ewd.finder, tune)^2)), 3)
tune=1/4
round(c(#150*mean(apply(data,1,  mle.finder)^2),
  150*mean(apply(data,1,  dpd.finder, dpd.ewd.link(tune))^2),
  150*mean(apply(data,1,  ewd.finder, tune)^2)), 3)
tune=1
round(c(#150*mean(apply(data,1,  mle.finder)^2),
  150*mean(apply(data,1,  dpd.finder, dpd.ewd.link(tune))^2),
  150*mean(apply(data,1,  ewd.finder, tune)^2)), 3)
tune=4
round(c(#150*mean(apply(data,1,  mle.finder)^2),
  150*mean(apply(data,1,  dpd.finder, dpd.ewd.link(tune))^2),
  150*mean(apply(data,1,  ewd.finder, tune)^2)), 3)
tune=16
round(c(#150*mean(apply(data,1,  mle.finder)^2),
  150*mean(apply(data,1,  dpd.finder, dpd.ewd.link(tune))^2),
  150*mean(apply(data,1,  ewd.finder, tune)^2)), 3)


n<-seq(10, 100, 10)
op<-function(n0, data){
  return(round(c(mean(apply(data[, 1:n0], 1, mle.finder)^2), 
                 mean(apply(data[, 1:n0], 1, ewd.finder, tune=1/16)^2), 
                 mean(apply(data[, 1:n0], 1, ewd.finder, tune=1/4)^2), 
                 mean(apply(data[, 1:n0], 1, ewd.finder, tune=1/1)^2), 
                 mean(apply(data[, 1:n0], 1, ewd.finder, tune=4)^2), 
                 mean(apply(data[, 1:n0], 1, ewd.finder, tune=16)^2)), 3))
}

plot.data<-sapply(n, op, data=data)

plot_ly(x=~n[1:10], y=~plot.data[1,1:10], type="scatter", name="MLE", mode="lines")%>%
  add_trace(y=~plot.data[2,1:10], name="EWD(1/16)", mode="lines")%>%
  add_trace(y=~plot.data[3,1:10], name="EWD(1/4)", mode="lines")%>%
  add_trace(y=~plot.data[4,1:10], name="EWD(1)", mode="lines")%>%
  add_trace(y=~plot.data[5,1:10], name="EWD(4)", mode="lines")%>%
  add_trace(y=~plot.data[6,1:10], name="EWD(16)", mode="lines")%>%
  layout(yaxis = list(linecolor = "black", 
                      linewidth = 0.5,
                      mirror = T, 
                      title="MSE"),
         xaxis = list(linecolor = "black", 
                      linewidth = 0.5, 
                      mirror = T, 
                      title="n"),
         title="Plotting MSE of various MEWDEs.")




estimates<-function(data){
    return(c(ewd.finder(data, tune=16),
             ewd.finder(data, tune=1),
             ewd.finder(data, tune=1/2), 
             ewd.finder(data, tune=1/4), 
             ewd.finder(data, tune=1/8),
             ewd.finder(data, tune=1/16),
             ewd.finder(data, tune=1/32),
             ewd.finder(data, tune=1/64),
             ewd.finder(data, tune=1/128),
             ewd.finder(data, tune=1/256),
             ewd.finder(data, tune=1/512),
             
             dpd.finder(data, tune=dpd.ewd.link(16)),
             dpd.finder(data, tune=dpd.ewd.link(1)),
             dpd.finder(data, tune=dpd.ewd.link(1/2)),
             dpd.finder(data, tune=dpd.ewd.link(1/4)),
             dpd.finder(data, tune=dpd.ewd.link(1/8)),
             dpd.finder(data, tune=dpd.ewd.link(1/16)),
             dpd.finder(data, tune=dpd.ewd.link(1/32)),
             dpd.finder(data, tune=dpd.ewd.link(1/64)),
             dpd.finder(data, tune=dpd.ewd.link(1/128)),
             dpd.finder(data, tune=dpd.ewd.link(1/256)),
             dpd.finder(data, tune=dpd.ewd.link(1/512)),
             
             mle.finder(data)))
}
n=100
r=1000
alpha=0
mu.1=0
mu.2=5
data<-data.gen(n,r,alpha,mu.1,mu.2)

est<-t(apply(data, 1, estimates))
beepr::beep()
est.means<-apply(est, 2, mean)
est.var<-apply(est, 2, var)

est.means
n*est.var