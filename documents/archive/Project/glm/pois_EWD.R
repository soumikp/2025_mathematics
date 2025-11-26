trial<-read.table("trial.txt", header=FALSE)
trial<-trial[,-1]
data<-cbind(as.numeric(trial$V2)+
              as.numeric(trial$V3)+
              as.numeric(trial$V4)+
              as.numeric(trial$V5),
            as.numeric(trial$V6),
            as.numeric(trial$V7),
            as.numeric(trial$V8))
colnames(data)<-c("y", "Trt", "Base", "Age")
data<-data.frame(data)

start<-as.numeric(coefficients(robustbase::glmrob(y~Trt + Base + Age + Base*Trt,
                                                  data=data,
                                                  family=poisson(link = "log"))))

data<-cbind(data$y, 
            rep(1, nrow(data)), 
            data$Trt, 
            data$Base, 
            data$Age, 
            data$Trt*data$Base)



### ewd Poisson regression setup.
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

##### b.dash.ewd function #####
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
  
  beta<-par
  
  mean<-exp(as.numeric(crossprod(data[-1], beta)))
  
  sample<-b.dash.ewd(dpois(data[1], 
                           mean), 
                     tune=tune)
  
  pop.helper<-function(x){
    (b.dash.ewd(dpois(x, 
                      mean), 
                tune=tune)*dpois(x, 
                                 mean)) - b.ewd(dpois(x, 
                                                      mean), 
                                                tune=tune)
  }
  pop<-sum(sapply(1:2^12, pop.helper))
  return((pop-sample))
}

ewd.div<-function(par, data, tune){
  mean(apply(data, 1, ewd.div.helper, par=par, tune=tune))
}

ewd.finder.base<-function(data, tune){
  optim(par=start,
        gr=NULL,
        fn=ewd.div, 
        data=data,
        tune=tune, 
        control=list(maxit=250))$par
}

ewd.finder.base(data, 1)
#ewd.finder.base(data, 1/512)