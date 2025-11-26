###### ewd regression setup ######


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

##### dpd regression ####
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


###### avar matrix finder #####
## j matrix ##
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

  return(data%*%t(data)*integrate(j.block1.helper, 
                           data = data, 
                           parm = parm, 
                           tune = tune, 
                           lower = -Inf, 
                           upper = Inf)$value)
}

j.block2.base <- function(data,
                          parm, 
                          tune){
  return(integrate(j.block2.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -Inf, 
            upper = Inf)$value)
}




j <- function(data, 
              parm, 
              tune){
  j.mat <- matrix(0, 
                  nrow = (ncol(data)), 
                  ncol = (ncol(data)))
  
  for(i in 1:nrow(data)){
    temp <- rbind(cbind(j.block1.base(data[i,-1], 
                                      parm = parm, 
                                      tune = tune), 
                        0), 
                  0)
    
    temp[nrow(temp), ncol(temp)] <- j.block2.base(data[i,-1], 
                                                  parm = parm, 
                                                  tune = tune)
    j.mat <- j.mat + temp
  }
  j.mat/nrow(data)
}


## psi vector ##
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
  return(integrate(psi.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -1e+8, 
            upper = 1e+8)$value)
}

psi <- function(data, parm, tune){
  psi.mat <- matrix(0, 
                    ncol = ncol(data), 
                    nrow = ncol(data))
  
  for(i in 1:nrow(data)){
    temp <- psi.base(data = data[i,-1], 
                     parm = parm, 
                     tune = tune)^2
    
    psi.mat[nrow(psi.mat), ncol(psi.mat)] <- psi.mat[nrow(psi.mat), ncol(psi.mat)] + temp
  }
  psi.mat/nrow(data)
}
#psi(data, parm, tune)


## k matrix ##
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
  return(data%*%t(data)*integrate(k.block1.helper, 
                           data = data, 
                           parm = parm, 
                           tune = tune, 
                           lower = -Inf, 
                           upper = Inf)$value)
}

k.block2.base <- function(data,
                          parm, 
                          tune){
  return(integrate(k.block2.helper, 
            data = data, 
            parm = parm, 
            tune = tune, 
            lower = -Inf, 
            upper = Inf)$value)
}




k <- function(data, 
              parm, 
              tune){
  k.mat <- matrix(0, 
                  nrow = (ncol(data)), 
                  ncol = (ncol(data)))
  
  for(i in 1:nrow(data)){
    temp <- rbind(cbind(k.block1.base(data[i,-1], 
                                      parm = parm, 
                                      tune = tune), 
                        0), 
                  0)
    
    temp[nrow(temp), ncol(temp)] <- k.block2.base(data[i,-1], 
                                                  parm = parm, 
                                                  tune = tune)
    k.mat <- k.mat + temp
  }
  k.mat/nrow(data) - psi(data, 
                         parm, 
                         tune)
}
## avar mat ##
avar.mat <- function(data, 
                     parm, 
                     tune){
  solve(j(data, parm, tune))%*%
    k(data, parm, tune)%*%
    solve(j(data, parm, tune))
}









##### simple linear regression ####
setwd("/Users/soumikp/Google Drive - Umich/Project/exploratory/i_nonHom")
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


data <- as.matrix(cbind(data[,5], 1, data[,2]))

pilot <- dpd.finder(data = data, 0.5)

mse <- function(tune, data){
  estim <- ewd.finder(data = data, tune)
  sum((estim - pilot)^2) + sum(diag(avar.mat(data, 
                                             parm = estim, 
                                             tune = tune)))/nrow(data)
}

mse(0.1, data)
mse(0.3, data)
mse(1, data)
mse(3, data)

tuners <- seq(0.1, 2, by = 0.1)
op <- NULL

for(i in tuners){
  op <- c(op, 
          mse(i, data))
}
plot(x = tuners, y = op, type = "o")
tuners[which.min(op)]



#### data ####
require(robustbase)
require(tidyverse)

data("alcohol")

data <- as_tibble(alcohol) %>% 
  select(SAG, V, Mass, logSolubility)

data <- as.matrix(cbind(data[,4], 1, data[,-4]))

pilot <- dpd.finder(data = data, 0.5)

mse <- function(tune, data){
  estim <- ewd.finder(data = data, tune)
  sum((estim - pilot)^2) + sum(diag(avar.mat(data, 
                                             parm = estim, 
                                             tune = tune)))
}

tuners <- seq(0.01, 0.7, 0.01)
op <- NULL

for(i in tuners){
  op <- c(op, 
          mse(i, data))
}
plot(x = tuners, y = op, type = "o")
tuners[which.min(op)]
ewd.finder(data, 0.66)

#install.packages("robustbase")
require(robustbase)

data("alcohol")

data <- as_tibble(alcohol) %>% 
  select(SAG, V, Mass, logSolubility)

mle <- lm(logSolubility~ V + Mass + SAG, data = data)
mle.d <- lm(logSolubility~., data = data[-c(11, 13, 33, 7), ])
lmm <- lmrob(logSolubility~., data = data, method = "MM")
lts <- MASS::ltsreg(logSolubility~., data = data)
lms <- MASS::lmsreg(logSolubility~., data = data)

op.2 <- t(rbind(mle$coefficients,
      lms$coefficients, 
      ewd.finder(data = cbind(data[,4], 1, data[,-4]), 0.1)[-5], 
      ewd.finder(data = cbind(data[,4], 1, data[,-4]), 0.4)[-5], 
      ewd.finder(data = cbind(data[,4], 1, data[,-4]), 0.7)[-5], 
      mle.d$coefficients))

data <- as.matrix(cbind(data[,4], 1, data[,-4]))

round(median(abs(lms$residuals - median(lms$residuals)))/0.67449, 3)

res <- c(mle$residuals,  mle.d$residuals, lms$residuals, data[,1] - data[,-1]%*%ewd.finder(data, 0.66)[-5])

resid <- as_tibble(x = res) %>% 
  add_column(es = c(rep("ML", 44), 
                            rep("ML+D", 40), 
                            rep("LMS", 44), 
                            rep("EWD(0.66)", 44))) %>% 
  mutate(es = as.factor(es)) %>% 
  add_column(fv = c(mle$fitted.values, 
                    mle.d$fitted.values, 
                    lms$fitted.values, 
                    data[,-1]%*%ewd.finder(data, 0.66)[-5]))
require(ggridges)
fig1 <- resid %>% 
  mutate(es = factor(es, levels = c("ML", "LMS", "EWD(0.66)", "ML+D")))%>% 
  ggplot(aes(x = fv, y = value, group = es)) + 
  geom_smooth(stat = "smooth", se = FALSE, color = "black") + 
  geom_point(aes(color= es), size = 2.5) + 
  facet_grid(rows = vars(es)) + 
  xlab("Fitted Value") + 
  ylab("Residual") + 
  theme_bw()+
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5), 
        plot.subtitle = element_text(hjust = 0.5),
        axis.title.x = element_text(size = 20), 
        axis.title.y = element_text(size = 20), 
        axis.text.x = element_text(size = 20, face = "bold"), 
        axis.text.y = element_text(size = 20, face = "bold"), 
        strip.text.y = element_text(size = 20)) + 
  labs(title = "", 
       subtitle = "") + 
  scale_color_manual(name = "Estimator", 
                     values = RColorBrewer::brewer.pal(5, "Dark2")[-4])
  
require(ggridges)
fig2 <- resid %>% 
  mutate(es = factor(es, levels = c("ML", "LMS", "EWD(0.66)", "ML+D")))%>% 
  ggplot(aes(x = value, y = es, group = es, fill = es)) + 
  geom_density_ridges(jittered_points = TRUE, 
                      point_shape = '|', 
                      point_size = 8,
                      position = position_points_jitter(width = 0.02, height = 0),
                      color = "RED",
                      scale = 0.9) + 
  stat_density_ridges(quantile_lines = TRUE, 
                      quantiles = c(0.25, 0.5, 0.75),  
                      scale = 0.9)+ 
  xlab("Residual") + 
  ylab("Estimator") + 
  theme_bw()+ 
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5), 
        plot.subtitle = element_text(hjust = 0.5),
        axis.title.x = element_text(size = 20), 
        axis.title.y = element_text(size = 20), 
        axis.text.x = element_text(size = 20, face = "bold"), 
        axis.text.y = element_text(size = 20, face = "bold"), ) + 
  labs(title = "", 
       subtitle = "") + 
  scale_fill_manual(name = "Estimator", 
                     values = RColorBrewer::brewer.pal(5, "Dark2")[-4])

fig3 <- resid %>% 
  mutate(es = factor(es, levels = c("ML","LMS", "EWD(0.66)","ML+D")))%>% 
  ggplot(aes(x = value, y = es, group = es, fill = es)) + 
  geom_boxplot(outlier.size = 3) +
  xlab("Residual") + 
  ylab("Estimator") + 
  theme_bw()+ 
  theme(legend.position = "none", 
        plot.title = element_text(hjust = 0.5), 
        plot.subtitle = element_text(hjust = 0.5), 
        axis.title.x = element_text(size = 20), 
        axis.title.y = element_text(size = 20), 
        axis.text.x = element_text(size = 20, face = "bold"), 
        axis.text.y = element_text(size = 20, face = "bold")
        ) + 
  labs(title = "") + 
  scale_fill_manual(name = "Estimator", 
                     values = RColorBrewer::brewer.pal(5, "Dark2")[-4])

ggsave("f1.pdf", fig1, dpi = 300)
ggsave("f2.pdf", fig2, dpi = 300)
ggsave("f3.pdf", fig3, dpi = 300)




require(ggpubr)
ggsave("f23.pdf", 
       ggarrange(fig1, fig2, ncol = 1, nrow = 2), 
       width = 1366/2, 
       height = 768/2, 
       units = "mm", 
       dpi = 300)






resid <- resid %>% 
  add_column(id = c(c(1:44), c(1:40), c(1:44), c(1:44)))


resid %>% 
  filter(es == "LMS") %>% 
  mutate(res = abs(value)) %>% 
  select(res, id) %>% 
  arrange(desc(res))

resid %>% 
  filter(es == "EWD(0.66)") %>% 
  mutate(res = abs(value)) %>% 
  select(res, id) %>% 
  arrange(desc(res))

# filtered out: 7, 11, 13, 33, 

#### data ####
require(robustbase)
require(tidyverse)

data("telef")

data <- as_tibble(telef) %>% 
  select(Year, Calls)

data <- as.matrix(cbind(data[,2], 1, data[,-2]))

pilot <- dpd.finder(data = data, 0.5)

mse <- function(tune, data){
  estim <- ewd.finder(data = data, tune)
  sum((estim - pilot)^2) + sum(diag(avar.mat(data, 
                                             parm = estim, 
                                             tune = tune)))
}

tuners <- seq(0.05, 1, 0.05)
op <- NULL

for(i in tuners){
  op <- c(op, 
          mse(i, data))
}
plot(x = tuners, y = op, type = "o")
tuners[which.min(op)]
ewd.finder(data, 0.66)


summary(lm(Calls~Year, data = data.frame(data[-c(15:21),-2])))
