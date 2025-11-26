# 
# results.ewd<-NULL
# results.dpd<-NULL

set.seed(1000)

cont.sd=5
alpha=0.2
r=2000
n=200
data<-t(replicate(r, data.gen(cont.sd=cont.sd, cont.prop=alpha, n=n)))


estim.ewd<-cbind(apply(data, 1, mle.finder), 
                 apply(data, 1, ewd.finder, tune=1/1024), 
                 #apply(data, 1, ewd.finder, tune=1/512), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, ewd.finder, tune=1/128),
                 #apply(data, 1, ewd.finder, tune=1/64),
                 #apply(data, 1, ewd.finder, tune=1/32),
                 apply(data, 1, ewd.finder, tune=1/16), 
                 #apply(data, 1, ewd.finder, tune=1/8),
                 #apply(data, 1, ewd.finder, tune=1/4),
                 apply(data, 1, ewd.finder, tune=1/2),
                 #apply(data, 1, ewd.finder, tune=1),
                 #apply(data, 1, ewd.finder, tune=2),
                 apply(data, 1, ewd.finder, tune=4))
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target=1), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder), 
                 apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/1024)), 
                 #apply(data, 1, ewd.finder, tune=1/512), 
                 #apply(data, 1, ewd.finder, tune=1/256), 
                 apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/128)),
                 #apply(data, 1, ewd.finder, tune=1/64),
                 #apply(data, 1, ewd.finder, tune=1/32),
                 apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/16)), 
                 #apply(data, 1, ewd.finder, tune=1/8),
                 #apply(data, 1, ewd.finder, tune=1/4),
                 apply(data, 1, dpd.finder, tune=ewd.dpd.link(1/2)),
                 #apply(data, 1, ewd.finder, tune=1),
                 #apply(data, 1, ewd.finder, tune=2),
                 apply(data, 1, dpd.finder, tune=ewd.dpd.link(4)), 
                 apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target=1), 3))

# table<-round(rbind(results.ewd[1,]/results.ewd[1,],
#              results.ewd[1,]/results.dpd[1,],
#              results.ewd[1,]/results.ewd[2,],
#              results.ewd[1,]/results.dpd[2,],
#              results.ewd[1,]/results.ewd[3,],
#              results.ewd[1,]/results.dpd[3,],
#              results.ewd[1,]/results.ewd[4,],
#              results.ewd[1,]/results.dpd[4,],
#              results.ewd[1,]/results.ewd[5,],
#              results.ewd[1,]/results.dpd[5,],
#              results.ewd[1,]/results.ewd[6,],
#              results.ewd[1,]/results.dpd[6,]),3)
# # 
# # 
# rownames(table)<-c("MLE", "D(0.098)", "E(0.001)",
#                    "D(0.177)", "E(0.004)",
#                    "D(0.551)", "E(0.063)",
#                    "D(0.884)", "E(0.5)",
#                    "D(0.983)", "E(4)", "L2")
# stargazer::stargazer(table)

