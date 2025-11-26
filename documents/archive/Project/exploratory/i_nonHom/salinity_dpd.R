# ### dpd regression setup - Hertzsprung-Russel star-cluster data.
# 
# ##### b.dpd function #####
# b.dpd<-function(x, tune){
#   h0<-function(x, tune){ifelse(tune==0, x*log(x), ((x^(1+tune) - x)/tune))}
#   h1<-function(x, tune){sapply(x, h0, tune=tune)}
#   h1(x, tune)
# }
# 
# b.dash.dpd<-function(x, tune){
#   h0<-function(x, tune){ifelse(tune==0,
#                                log(x),
#                                (((1+tune)*(x^(tune)) - 1)/tune))}
#   h1<-function(x, tune){sapply(x, h0, tune=tune)}
#   h1(x, tune)
# }
# 
# ##### optim approach #####
# dpd.div.helper<-function(data,
#                          par,
#                          tune){
# 
#   beta<-par[-length(par)]
#   sd<-par[length(par)]
# 
#   mean<-as.numeric(crossprod(data[-1], beta))
# 
#   sample<-b.dash.dpd(dnorm(data[1],
#                            mean,
#                            sd),
#                      tune=tune)
# 
#   pop.helper<-function(x){
#     (b.dash.dpd(dnorm(x,
#                       mean,
#                       sd),
#                 tune=tune)*dnorm(x,
#                                  mean,
#                                  sd) - b.dpd(dnorm(x,
#                                                    mean,
#                                                    sd),
#                                              tune=tune))
#   }
#   pop<-integrate(pop.helper, -Inf, Inf)$value
#   return(pop-sample)
# }
# 
# dpd.div<-function(par, data, tune){
#   mean(apply(data, 1, dpd.div.helper, par=par, tune=tune))
# }
# 
# start<-rbind(c(9.59, 0.77, -0.03, -0.3, 1.33), 
#              c(23.39, 0.7, -0.25, -0.84, 0.99))


tune=1
dpd.1.op<-constrOptim(start[1,],
                      grad=NULL,
                      dpd.div,
                      data=data,
                      ui=rbind(c(0, 0, 0, 0, 1)),
                      ci=c(0.1),
                      tune=tune)
dpd.2.op<-constrOptim(start[2,],
                      grad=NULL,
                      dpd.div,
                      data=data,
                      ui=rbind(c(0, 0, 0, 0, 1)),
                      ci=c(0.1),
                      tune=tune)
ifelse(dpd.1.op$value<dpd.2.op$value, dpd.1.op$par, dpd.2.op$par)