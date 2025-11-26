# set.seed(1000)
# 
# alpha=0.0
# r=2000
# n=500
# subset<-t(replicate(r, sample(c(rnorm(n*(1-alpha)), rnorm(n*(alpha), mean=5)))))
# 
# 

cbbPalette <- c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")


index<-100

results.ewd <- NULL

data <- t(replicate(2000, data.gen(5, 0.05, 500)))

while(index<=500){
  index<-index+25
  
  subset<-data[,1:index]
  
  estim.ewd<-cbind(apply(subset, 1, mle.finder),
                   apply(subset, 1, ewd.finder, tune=1/1024), 
                   apply(subset, 1, ewd.finder, tune=1/256), 
                   apply(subset, 1, ewd.finder, tune=1/64),  
                   apply(subset, 1, ewd.finder, tune=1/16),  
                   apply(subset, 1, ewd.finder, tune=1/4),  
                   apply(subset, 1, ewd.finder, tune=1),  
                   apply(subset, 1, ewd.finder, tune=4),  
                   apply(subset, 1, ewd.finder, tune=16))
  
  results.ewd<-cbind(results.ewd, apply(estim.ewd, 2, mse, target = 0))
}

beepr::beep(1)

results[2,]<-results.ewd[1,]/results.ewd[2,]

pal<-wesanderson::wes_palette("Darjeeling1", 5, "continuous")

require(ggplot2)
ggplot(results.ewd, aes(x= seq(100, 475, 25), y =  results.ewd[1, ])) + 
  geom_line()

plot(x=seq(125, 500, 25), results.ewd[1,], type="l", lty=1, col=pal[1], lwd=2, ylim=c(0, max(results.ewd)))
points(x=seq(125, 500, 25), results.ewd[3,], type="l", lty=2, col=pal[2], lwd=2)
points(x=seq(125, 500, 25), results.ewd[5,], type="l", lty=3, col=pal[3], lwd=2)
points(x=seq(125, 500, 25), results.ewd[7,], type="l", lty=4, col=pal[4], lwd=2)
points(x=seq(125, 500, 25), results.ewd[9,], type="l", lty=5, col=pal[5], lwd=2)

data.long <- NULL


colnames(results.ewd) = seq(100, 475, 25)
rownames(results.ewd) = c("1: 0 (in limit)", 
                          "2: 1/1024", 
                          "3: 1/256", 
                          "4: 1/64", "5: 1/16", "6: 1/4", "7: 1", "8: 4", "9: 16")

for(i in 1:9){
  for(j in 1:16){
    data.long <- rbind(data.long, c(rownames(results.ewd)[i], 
                   colnames(results.ewd)[j], 
                   results.ewd[i,j]))
  }
}

data.long <- as_tibble(data.long)

data.long <- data.long %>% mutate(V1 = as.factor(V1), 
                                  V2 = as.numeric(V2), 
                                  V3 = as.numeric(V3)) %>%
  rename(beta = V1, 
         n = V2, 
         MSE = V3)


ggplot(data.long %>% filter(beta %in% c("2: 1/1024", 
                                        "4: 1/64", 
                                        
                                        "6: 1/4", 
                                        "7: 1", 
                                        "8: 4")), 
       aes(x = n, y = 100*MSE, color = beta, linetype = beta)) +
  geom_line() + 
  geom_point() +
  labs(linetype = expression(beta), 
       color = expression(beta)) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=14), 
        legend.text=element_text(size=14)) + 
  ylab("MSE (multiplied by 100)") + 
  xlab("Sample size (n)")+
  guides(color = guide_legend(nrow =1)) + 
  # labs(title = expression(paste("Weight functions of some members of DPD(", 
  #                               alpha, ") family", sep = "")), 
  #      subtitle = expression(paste(alpha,"">="0", sep = ""))) +
  scale_color_manual(values=cbbPalette[2:7], 
                     labels = c("1/1024", 
                                "1/64", 
                                 
                                "1/4", 
                                "1", 
                                "4")) + 
  scale_linetype_manual(values = 1:6,
                     labels = c("1/1024", 
                                "1/64", 
                                
                                "1/4", 
                                "1", 
                                "4"))
