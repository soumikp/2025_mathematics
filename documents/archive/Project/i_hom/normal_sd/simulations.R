# results.ewd<-NULL
# results.dpd<-NULL

set.seed(1000)
data<-data.gen(200, 5000, 0.05, 1, 3)

n=200

estim.ewd<-cbind(apply(data, 1, mle.finder),
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/64),  
                 apply(data, 1, ewd.finder, tune=1/16),  
                 apply(data, 1, ewd.finder, tune=1/4),  
                 #apply(data, 1, ewd.finder, tune=1),  
                 apply(data, 1, ewd.finder, tune=4)  
                 #apply(data, 1, ewd.finder, tune=16)
)
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/1024)),
  # apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/256)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/64)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/16)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/4)),
  #apply(data, 1, dpd.finder, tune=ewd.dpd.link(1)),
  apply(data, 1, dpd.finder, tune=ewd.dpd.link(4)),
  apply(data, 1, dpd.finder, tune=1))

results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 1), 3))

beepr::beep(1)













# 
# 
# 
# 
# 
# 
# tune=1/16
# round(c(150*mean((apply(data,1,  mle.finder) - 1)^2),
#         150*mean((apply(data,1,  dpd.finder, dpd.ewd.link(tune)) - 1)^2),
#         150*mean((apply(data,1,  ewd.finder, tune) - 1)^2)), 3)
# beepr::beep(1)
# tune=1/4
# round(c(#150*mean((apply(data,1,  mle.finder) - 1)^2),
#   150*mean((apply(data,1,  dpd.finder, dpd.ewd.link(tune)) - 1)^2),
#   150*mean((apply(data,1,  ewd.finder, tune) - 1)^2)), 3)
# beepr::beep(1)
# tune=1
# round(c(#150*mean((apply(data,1,  mle.finder) - 1)^2),
#   150*mean((apply(data,1,  dpd.finder, dpd.ewd.link(tune)) - 1)^2),
#   150*mean((apply(data,1,  ewd.finder, tune) - 1)^2)), 3)
# beepr::beep(1)
# tune=4
# round(c(#150*mean((apply(data,1,  mle.finder) - 1)^2),
#   150*mean((apply(data,1,  dpd.finder, dpd.ewd.link(tune)) - 1)^2),
#   150*mean((apply(data,1,  ewd.finder, tune) - 1)^2)), 3)
# beepr::beep(1)
# tune=16
# round(c(#150*mean((apply(data,1,  mle.finder) - 1)^2),
#   150*mean((apply(data,1,  dpd.finder, dpd.ewd.link(tune)) - 1)^2),
#   150*mean((apply(data,1,  ewd.finder, tune) - 1)^2)), 3)
# beepr::beep(1)
# 
# 
# 
# 
# 
# 
# 
# 
# n<-seq(10, 100, 10)
# op<-function(n0, data){
#   return(round(c(mean(apply(data[, 1:n0], 1, mle.finder)^2), 
#                  mean(apply(data[, 1:n0], 1, ewd.finder, tune=1/16)^2), 
#                  mean(apply(data[, 1:n0], 1, ewd.finder, tune=1/4)^2), 
#                  mean(apply(data[, 1:n0], 1, ewd.finder, tune=1/1)^2), 
#                  mean(apply(data[, 1:n0], 1, ewd.finder, tune=4)^2), 
#                  mean(apply(data[, 1:n0], 1, ewd.finder, tune=16)^2)), 3))
# }
# 
# plot.data<-sapply(n, op, data=data)
# 
# plot_ly(x=~n[1:10], y=~plot.data[1,1:10], type="scatter", name="MLE", mode="lines")%>%
#   add_trace(y=~plot.data[2,1:10], name="EWD(1/16)", mode="lines")%>%
#   add_trace(y=~plot.data[3,1:10], name="EWD(1/4)", mode="lines")%>%
#   add_trace(y=~plot.data[4,1:10], name="EWD(1)", mode="lines")%>%
#   add_trace(y=~plot.data[5,1:10], name="EWD(4)", mode="lines")%>%
#   add_trace(y=~plot.data[6,1:10], name="EWD(16)", mode="lines")%>%
#   layout(yaxis = list(linecolor = "black", 
#                       linewidth = 0.5,
#                       mirror = T, 
#                       title="MSE"),
#          xaxis = list(linecolor = "black", 
#                       linewidth = 0.5, 
#                       mirror = T, 
#                       title="n"),
#          title="Plotting MSE of various MEWDEs.")
# 
# 
