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





# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# data <- data %>% filter(GDP <= 8e+04)
# 
# data <- cbind(data$Deaths, rep(1, nrow(data)), data$GDP)
# 
# 
# ewd.op <- rbind(lm(data[,1]~data[,3])$coefficients, 
#             ewd.finder(data, 1/512)[-3],
#             ewd.finder(data, 1/4)[-3])
# 
# 
# 
# 
# 
# p1 <- ggplot(data.frame(data), 
#        aes(x = data[,3], 
#            y = data[,1])) + 
#   geom_point()  + 
#   geom_abline(aes(intercept = ewd.op[1,1], 
#               slope = ewd.op[1,2], 
#               color = "LSE")) +
#   geom_abline(aes(intercept = ewd.op[2,1], 
#               slope = ewd.op[2,2], 
#               color = "EWD(1/512)")) +
#   geom_abline(aes(intercept = ewd.op[3,1], 
#                   slope = ewd.op[3,2], 
#                   color = "EWD(1/4)")) +
#   # geom_abline(aes(intercept = ewd.op[4,1], 
#   #                 slope = ewd.op[4,2], 
#   #                 color = "EWD(1)")) +
#   # geom_abline(aes(intercept = ewd.op[3,1], 
#   #             slope = ewd.op[3,2], 
#   #             color = "EWD(4)")) +
#   # geom_abline(aes(intercept = ewd.op[4,1], 
#   #             slope = ewd.op[4,2], 
#   #             color = "EWD(4)")) + 
#   theme_bw() + 
#   theme(legend.position = "bottom") + 
#   xlab("GDP per capita (in $)") + 
#   ylab("Age standardized national homicide rate") +
#   labs(title = "Regression lines fit to GDP/Homicide data",
#          color='Regression lines:') 
# 
# ewd.op <- rbind(lm(new.data[,1]~new.data[,3])$coefficients, 
#                 ewd.finder(new.data, 1/256)[-3],
#                 ewd.finder(new.data, 1/2)[-3]
# )
# 
# 
# 
# p2 <- ggplot(data.frame(new.data), 
#        aes(x = new.data[,3], 
#            y = new.data[,1])) + 
#   geom_point()  + 
#   geom_abline(aes(intercept = ewd.op[1,1], 
#                   slope = ewd.op[1,2], 
#                   color = "LSE")) +
#   geom_abline(aes(intercept = ewd.op[2,1],
#                   slope = ewd.op[2,2],
#                   color = "EWD(1/256)")) +
#   geom_abline(aes(intercept = ewd.op[3,1], 
#                   slope = ewd.op[3,2], 
#                   color = "EWD(1/2)")) +
#   # geom_abline(aes(intercept = ewd.op[2,1], 
#   #                 slope = ewd.op[2,2], 
#   #                 color = "EWD(1/8)")) +
#   # geom_abline(aes(intercept = ewd.op[3,1], 
#   #             slope = ewd.op[3,2], 
#   #             color = "EWD(4)")) +
#   # geom_abline(aes(intercept = ewd.op[4,1], 
#   #             slope = ewd.op[4,2], 
#   #             color = "EWD(4)")) + 
#   theme_bw() + 
#   theme(legend.position = "bottom") + 
#   xlab("Log-transformed health spending per capita (in $)") + 
#   ylab("Life expectancy at birth (in years)") +
#   labs(title = "Regression lines fit to log-transformed Health Spending/Life expectancy data",
#        color='Regression lines:') 
# 
# 







# 
# op<-NULL
# 
# start<-rbind(c(6.793, -0.413, 0.565), 
#              c(-8.405,3.062,0.392))
# 
# 
# ##### comparing outputs #####
# ##change value of tune here. 
# tune=0.5
# 
# constrOptim(start[1,], 
#             grad=NULL,
#             ewd.div, 
#             data=data, 
#             ui=rbind(c(0,0, 1)), 
#             ci=c(0.01),
#             tune=tune)$par
# 
# constrOptim(start[2,], 
#             grad=NULL,
#             ewd.div, 
#             data=data, 
#             ui=rbind(c(0,0, 1)), 
#             ci=c(0),
#             tune=tune)
# 
# beepr::beep()
# 
# op.1$par
# op.2$par
# 
# op<-cbind(op, 
#           c(tune, op.1$par))

# 
# 
# ##### multivariate regression #####
# require(tidyverse)
# require(foreign)
# data <- as_tibble(read.dta("https://stats.idre.ucla.edu/stat/data/crime.dta"))
# 
# mle <- lm(crime ~ pctmetro + 
#               pctwhite + 
#               pcths, data = data)
# summary(mle)
# 
# mle.d <- lm(crime ~ pctmetro + 
#               pctwhite + 
#               pcths, data = data[-c(11, 25, 51),])
# summary(mle.d)
# 
# lts <- MASS::ltsreg(crime ~ pctmetro + 
#                             pctwhite + 
#                             pcths, 
#                           data = data)
# summary(lts)
# 
# lms <- MASS::lmsreg(crime ~ pctmetro + 
#                       pctwhite + 
#                       pcths, 
#                     data = data)
# lms
# 
# 
# data.mat <- as.matrix(data %>% select(c(crime, pctmetro, pctwhite, pcths)))
# data.mat <- cbind(data.mat[,1], 
#                   1, 
#                   data.mat[,2], 
#                   data.mat[,3], 
#                   data.mat[,4])
# ewd.finder(data.mat, 0.04)
# ewd.finder(data.mat, 0.5)
