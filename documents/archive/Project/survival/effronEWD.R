#### helper function ####
risk.set<-function(val, data){
  return(sum(data>=val))
}
u.base<-function(x, theta){return(1-theta*x)}
u<-function(x, theta){return(sapply(x, u.base, theta=theta))}
kaplan.meier.mass<-function(data){
  y<-data[1:(length(data)/2)]
  d<-data[((length(data)/2)+1):length(data)]
  x<-unique(sort(y[d==1])) #only look at observed distinct failures.
  del<-as.numeric(table(y[d==1])) #number of deaths at each bserved failure time. 
  n<-sapply(x, risk.set, data=y) #find risk set size at each observed failure time.
  s<-c(1, cumprod((1-del/n))) #KME as product limit estimator.
  op<-cbind(c(0, x), 1-s)
  op<-cbind(op[-1, 1], op[-1, 2] - op[-nrow(op) ,2])
  add.t<-sort(y[(!y %in% x) & y>max(x)])
  add.s<-rep((1-sum(op[,2]))/length(add.t), times=length(add.t))
  return(c(op[,1],add.t, op[,2], add.s))
}
censoring.fn<-function(times){
  obs.times<-times[1:(length(times)/2)]
  cens.times<-times[(length(times)/2 + 1):length(times)]
  
  d = (0.5 * (1 - sign(obs.times - cens.times)))
  y = cens.times * (1 - d) + obs.times * d
  return(c(y,d))
}

##### b.ewd function #####
b.ewd.base<-function(x, tune){
  g<--digamma(1)
  if(x==0){
    return (0)
  }else{
    return (#g*x - x + tune 
            tune+ g*x- tune*exp(-x/tune) + x*log(x/tune) + x*expint::expint_E1(x/tune))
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
    return (#g 
            g + log(x/tune) + expint::expint_E1(x/tune))
  }
}


b.dash.ewd<-function(x, tune){
  return(sapply(x, b.dash.ewd.base, tune=tune))
}


##### constrOptim approach #####
ewd.div.helper<-function(par, 
                         data,
                         tune){
  
  shape=par[2]
  scale=par[1]
  
  data<-cbind(data[1:(length(data)/2)], 
              data[(length(data)/2 + 1):(length(data))])
  
  
  comp1<-sum(b.dash.ewd(dweibull(data[,1], 
                                 shape=shape, 
                                 scale=scale), 
                        tune=tune)*
               data[,2])
  
  comp2.helper<-function(x){
    b.dash.ewd(dweibull(x, 
                        shape=shape, 
                        scale=scale), 
               tune=tune)*
      dweibull(x, 
               shape=shape, 
               scale=scale) - b.ewd(dweibull(x, 
                                             shape=shape, 
                                             scale=scale), 
                                    tune=tune)
  }
  comp2<-integrate(comp2.helper, 0.01, 2500)$value
  return((comp2 - comp1))
}

ewd.div<-function(data, tune){
  DEoptimR::JDEoptim(lower=c(1405, 0.01), 
                     upper=c(1500, 1), 
                     fn=ewd.div.helper,
                     data=data, 
                     tune=tune)$par
}



#### effron data ####
Adays <- c(7, 34, 42, 63, 64, 74, 83, 84, 91, 
           108, 112, 129, 133, 133, 139, 140, 140, 146, 
           149, 154, 157, 160, 160, 165, 173, 176, 185, 
           218, 225, 241, 248, 273, 277, 279, 297, 319, 
           405, 417, 420, 440, 523, 523, 583, 594, 
           1101, 1116, 1146, 1226, 1349, 1412, 1417)
Astatus <- rep(1,51)
Astatus[c(6,27,34,36,42,46,48,49,50)] <-0

a<-kaplan.meier.mass(c(Adays, Astatus))


ewd.div(a, 1)
