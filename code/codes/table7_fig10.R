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
















require(tidyverse)
require(data.table)

gdp <- read_tsv("rawdata_2004.txt")
gdp <- gdp %>% 
  mutate(Year = as.integer(Year)) %>%
  select(-ID) %>%
  filter(Year == 2017) %>%
  arrange(Country)
countries <- read_tsv("western_countries.txt")
countries <- countries %>% 
  mutate(Country = toupper(Country))
gdp <- gdp %>% filter(Country %in% countries$Country)



homicide <- read_csv("homicide-rates-from-firearms.csv")
homicide <- homicide %>% 
  filter(Year == 2017) %>% 
  mutate(Entity = toupper(Entity)) %>% 
  rename(Country  = Entity) %>% 
  rename(Deaths = `Deaths - Physical violence by firearm - Sex: Both - Age: Age-standardized (Rate) (deaths per 100,000)`)

data <- inner_join(gdp, homicide)%>% filter(GDP < 8e+04)


ggplot(data %>% filter(GDP < 8e+04), 
       aes(x = GDP, 
           y = Deaths)) +
  geom_point() 

summary(lm(Deaths~GDP, data = data %>% filter(Country != "UNITED STATES")))


ewd.op <- rbind(lm(LE ~  HE, data = data)$coefficients,
                ewd.finder(cbind(data$LE, rep(1, nrow(data)), data$HE), 1/16)[1:2],
                ewd.finder(cbind(data$LE, rep(1, nrow(data)), data$HE), 1/2)[1:2],
                lm(LE ~  HE, data = data[data$HE<8,])$coefficients)
ewd.op






