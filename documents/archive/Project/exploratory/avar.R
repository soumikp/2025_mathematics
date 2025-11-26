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

x<-seq(0.0001, 2, 0.0001)
y.ewd<-sapply(x, tune.avar.ewd)
y.dpd<-sapply(x, tune.avar.dpd)



par(mfrow=c(1,2))
plot(x=x[y.dpd<=1/0.5], 
     y=1/y.dpd[y.dpd<=1/0.5], 
     type="l", 
     ylim=c(0.5,1), 
     col="BLUE", 
     lwd=2, 
     xlab=expression(alpha),
     ylab=expression(paste("Eff(DPD(", alpha, "))")), 
     main=expression(paste("Plotting Eff(DPD(", alpha, "))" )))
grid()
abline(h=0.50, v=0)
plot(x=x[x<=2], 
     y=1/y.ewd[x<=2], 
     type="l", 
     ylim=c(0.50,1),
     col="ORANGE", 
     lwd=2, 
     xlab=expression(beta),
     ylab=expression(paste("Eff(EWD(", beta, "))")),
     main=expression(paste("Plotting Eff(EWD(", beta, "))" )))
grid()
abline(h=0.50, v=0)

p2<-plot_ly(x=~x, y=~y.ewd, type="scatter", mode="lines", name="MEWDE")%>%
  layout(title="Plotting A.Var of MEWDE and MDPDE", 
         xaxis=list(title="beta", linecolor="BLACK", linewidth=1, mirror=TRUE), 
         yaxis=list(linecolor="BLACK", linewidth=1, mirror=TRUE))

p1<-plot_ly(x=~x, y=~y.dpd, type="scatter", mode="lines", name="MDPDE")%>%
  layout(title="Plotting A.Var of MEWDE and MDPDE", 
         xaxis=list(title="alpha", linecolor="BLACK", linewidth=1, mirror=TRUE), 
         yaxis=list(linecolor="BLACK", linewidth=1, mirror=TRUE))

p<-subplot(p1, p2, nrows=1, titleX=TRUE)
         













plot(x, y, type="l",
     lwd=3,
     xlab="K",
     ylab="A.VAR. of Tn(k)", 
     main="Variation of asymptotic variation of Tn(k) with k.")
abline(h=1, v=0)

points(x1, y1, pch=20, col="RED", 
       lwd=3)


