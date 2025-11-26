n=100
alpha=0.2
data<-t(replicate(1000, sample(c(rnorm(n*(1-alpha), 0, 1),
                                 rnorm(n*(alpha), 5, 1)))))

tune=0.5
ewd.est<-apply(data, 1, ewd.finder, tune=tune)
dpd.est<-apply(data, 1, dpd.finder, tune=dpd.ewd.link(tune))

mean(ewd.est^2)
mean(dpd.est^2)

par(mfrow=c(1,1))
boxplot(ewd.est, dpd.est, horizontal = TRUE)
abline(v=0, lty=3, col="RED", lwd=2)
# par(mfrow=c(1,2))
# hist(ewd.est)
# points(0,0, pch=20, col="RED")
# hist(dpd.est)

round(c(alpha, 
        tune, 
        dpd.ewd.link(tune),
        mean(ewd.est),
        100*var(ewd.est),
        mean(dpd.est),
        100*var(dpd.est)), 6)

write(t(round(c(alpha, 
                tune, 
  dpd.ewd.link(tune),
  mean(ewd.est),
  100*var(ewd.est),
  mean(dpd.est),
  100*var(dpd.est)), 6)), "op.txt", ncol=7, append=TRUE, sep="\t")
beepr::beep()