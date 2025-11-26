# ##### b.ewd function #####
# b.ewd.base<-function(x, tune){
#   g<--digamma(1)
#   if(x==0){
#     return (0)
#   }else{
#     return (g*x - x + tune - tune*exp(-x/tune) + x*log(x/tune) + x*expint::expint_E1(x/tune))
#   }
# }
# 
# 
# b.ewd<-function(x, tune){
#   return(sapply(x, b.ewd.base, tune=tune))
# }
# 
# 
# b.dash.ewd.base<-function(x, tune){
#   g<--digamma(1)
#   if(x==0){
#     return (0)
#   }else{
#     return (g + log(x/tune) + expint::expint_E1(x/tune))
#   }
# }
# 
# 
# 
# b.dash.ewd<-function(x, tune){
#   return(sapply(x, b.dash.ewd.base, tune=tune))
# }
# 
# 
# ##### optim approach #####
# ewd.div.helper<-function(data, 
#                          par, 
#                          tune){
#   
#   beta<-par[-length(par)]
#   sd<-par[length(par)]
#   
#   mean<-as.numeric(crossprod(data[-1], beta))
#   
#   sample<-b.dash.ewd(dnorm(data[1], 
#                            mean, 
#                            sd), 
#                      tune=tune)
#   
#   pop.helper<-function(x){
#     (b.dash.ewd(dnorm(x, 
#                       mean, 
#                       sd), 
#                 tune=tune)*dnorm(x, 
#                                  mean, 
#                                  sd) - b.ewd(dnorm(x,
#                                                    mean, 
#                                                    sd), 
#                                              tune=tune))
#   }
#   pop<-integrate(pop.helper, -Inf, Inf)$value
#   return((pop-sample))
# }
# 
# ewd.div<-function(par, data, tune){
#   mean(apply(data, 1, ewd.div.helper, par=par, tune=tune))
# }
# 
# 

start<-rbind(c(9.59, 0.77, -0.03, -0.3, 1.33), 
             c(23.39, 0.7, -0.25, -0.84, 0.99))



tune=0.01
round(constrOptim(start[1,],
            grad=NULL,
            ewd.div,
            data=data,
            ui=rbind(c(0, 0, 0, 0, 1)),
            ci=c(0.01),
            tune=tune)$par, 2)
