# 
# results.ewd<-NULL
# results.dpd<-NULL



set.seed(1000)

cont.mean=5
alpha=0.2
r=2000
n=200
data<-t(replicate(r, data.gen(cont.mean=cont.mean, cont.prop=alpha, n=n)))

# interim<-c(interim, 
#            round(n*mean(apply(data, 1, dpd.finder, tune=1)^2), 3))

  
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
results.ewd<-cbind(results.ewd, round(n*apply(estim.ewd, 2, mse, target = 0), 3))

estim.dpd<-cbind(#apply(data, 1, mle.finder),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/1024)),
                # apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/256)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/64)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/16)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(1/4)),
                 #apply(data, 1, dpd.finder, tune=ewd.link.dpd(1)),
                 apply(data, 1, dpd.finder, tune=ewd.link.dpd(4)),
                 apply(data, 1, dpd.finder, tune=1))
results.dpd<-cbind(results.dpd, round(n*apply(estim.dpd, 2, mse, target = 0), 3))
# 
# beepr::beep(1)
# 
# write.table(results.dpd, "dpd_final_2.txt")
# write.table(results.ewd, "ewd_final_2.txt")
# 
table<-round(rbind(results.ewd[1,]/results.ewd[1,],
                   results.ewd[1,]/results.dpd[1,],
                   results.ewd[1,]/results.ewd[2,],
                   results.ewd[1,]/results.dpd[2,],
                   results.ewd[1,]/results.ewd[3,],
                   results.ewd[1,]/results.dpd[3,],
                   results.ewd[1,]/results.ewd[4,],
                   results.ewd[1,]/results.dpd[4,],
                   results.ewd[1,]/results.ewd[5,],
                   results.ewd[1,]/results.dpd[5,],
                   results.ewd[1,]/results.ewd[6,],
                   results.ewd[1,]/results.dpd[6,]), 3)

rownames(table)<-c("MLE", "D(0.05)", "E(0.001)",
                   "D(0.1)", "E(0.004)",
                   "D(0.43)", "E(0.063)",
                   "D(0.74)", "E(0.25)",
                   "D(0.98)", "E(4)",
                   "$L_2$")
# 
