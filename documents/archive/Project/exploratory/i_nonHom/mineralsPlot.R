library(RobStatTM)

data(mineral)
#cont <- lmrobdet.control(bb = 0.5, efficiency = 0.85, family = "bisquare")

#LS fit
mineralls <- lm(zinc ~  copper, data=mineral)
#L2 fit
minerall1 <- dpd.finder(cbind(mineral[,2], rep(1, nrow(mineral)), mineral[,1]), 1)[1:2]
#LS without outlier fit
minerallssin <- lm(zinc ~ copper, data = mineral[-15,  ])


pp<-sample(wesanderson::wes_palette("Darjeeling1", 5, "continuous"))



x <- mineral[,1]
y <- mineral[,2]

d <- data.frame(x = x, y = y)

y.ls <- mineralls$fitted.values
y.l1 <- minerall1[1] + minerall1[1]*x
y.ls.od <- minerallssin$coefficients[1] + minerallssin$coefficients[2]*x
y.ewd.1 <- 15.21 + 0.034*x
y.ewd.2 <- 12.88 + 0.024*x
y.ewd.3 <- 10.99 + 0.070*x
y.lts <- 11.81 + 0.066*x

d <- data.frame(beta = as.factor(rep(c(1, 2, 3, 4, 5, 6, 7, 8), 
                                     each = length(x))), 
                y = c(y, y.ls, y.l1, y.ls.od, y.ewd.1, y.ewd.2, y.ewd.3, y.ewd.4),
                x = rep(x, times = 8))


ggplot(d, aes(x = x, y= y)) + 
  geom_point() + 
  geom_abline(aes(intercept = mineralls$coefficients[1], 
              slope = mineralls$coefficients[2], color = cbbPalette[1]), 
              size = 1.1) + 
  # geom_abline(aes(intercept = minerall1[1], 
  #                 slope = minerall1[2], color = cbbPalette[2])) + 
  geom_abline(aes(intercept = minerallssin$coefficients[1], 
                  slope = minerallssin$coefficients[2], color = cbbPalette[2]), 
              size = 1.1) + 
  geom_abline(aes(intercept = 15.21, 
                  slope = 0.034, color = cbbPalette[3]), 
              size = 1.1) + 
  geom_abline(aes(intercept = 12.88, 
                  slope = 0.024, color = cbbPalette[4]), 
              size = 1.1) + 
  geom_abline(aes(intercept = 10.99, 
                  slope = 0.070, color = cbbPalette[6]), 
              size = 1.1) + 
  geom_abline(aes(intercept = 11.81, 
                  slope = 0.066, color = cbbPalette[7]), 
              size = 1.1) + 
  scale_color_manual(values = cbbPalette[c(1,2,3,4,6,7)], 
                     labels = c("MLE", "L1", "MLE+D", "EWD(0.005)", 
                                "EWD(0.01)", "EWD(1)", "LTS"))+ 
  labs(color = expression(Fitted-line)) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=12), 
        legend.text=element_text(size=12)) + 
  ylab("Zinc content") + 
  xlab("Copper content")+
  guides(color = guide_legend(nrow =1))

  
  geom_line(size = 1.1) + 
  labs(color = expression(Curve)) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=10), 
        legend.text=element_text(size=10)) + 
  ylab("Density") + 
  xlab("x")+
  guides(color = guide_legend(nrow =1)) + 
  #geom_hline(yintercept = 0, linetype = 3, size = 0.5) + 
  #geom_vline(xintercept = 0, linetype = 3, size = 0.5) + 
  # labs(title = expression(paste("Weight functions of some members of DPD(", 
  #                               alpha, ") family", sep = "")), 
  #      subtitle = expression(paste(alpha,"">="0", sep = ""))) +
  scale_color_manual(values=cbbPalette[c(1,2,3,4,6,7)], 
                     labels = c("Kernel", 
                                "MLE", 
                                "EWD(0.07)", "EWD(8)", "L2", "MLE+D"))








plot(zinc ~ copper, data=mineral, pch=19, cex=1)

#MLE
abline(mineralls, lwd=3, col="BLACK")
#MLE+D
abline(minerallssin, lwd=3, lty= 2, col=pp[1])
#E(0.005)
abline(a=15.21, b=0.034, lwd=3, lty= 3, col=pp[2])
#E(0.01)
abline(a=12.88, b=0.024, lwd=3, lty= 4, col=pp[3])
# #E(0.05)
# abline(a=11.37, b=0.066, lwd=3, lty= 5, col=pp[4])
#E(1)
abline(a=10.99, b=0.070, lwd=3, lty= 5, col=pp[4])
#LTS
abline(a=11.81, b=0.066, lwd=3, lty= 6, col=pp[5])



legend("topleft", col=c("BLACK", pp), lty=c(1:7),lwd=3, legend=c("MLE", "MLE+D", "E(0.005)", "E(0.01)", "E(1)", "LTS"), bty="n", y.intersp=0.5)


# text(c(600,600,600), c(29,55,82), c("LS-15","L1", "LS"), cex=1.3)
# text(mineral[15,1], mineral[15,2]-6, "15", cex=1)