data<-data.frame(m = c(0.553, 0.570, 0.576, 0.601, 0.606, 0.606, 0.609, 0.611, 0.615, 0.628,
0.654, 0.662, 0.668, 0.670, 0.672, 0.690, 0.693, 0.749, 0.844, 0.933), 
n = rep(1, 20))

data1 <- data[data$m>0.7, ]

ggplot(data, aes(x = m)) + 
  geom_histogram(aes( y= ..density..), binwidth = density(data$m)$bw, 
                 color = cbbPalette[1], fill = "white", show.legend = TRUE) + 
  geom_point(aes(x = m, y = n), color = "BLACK") +
  geom_point(data = data1, aes(x = m, y = n), color = "RED") +
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=14), 
        legend.text=element_text(size=14)) + 
  ylab("Density") + 
  xlab("x") + 
  guides(color = guide_legend(nrow =1)) + 
  #geom_hline(yintercept = 0, linetype = 3, size = 0.5) + 
  #geom_vline(xintercept = 0, linetype = 3, size = 0.5) + 
  # labs(title = expression(paste("Weight functions of some members of DPD(", 
  #                               alpha, ") family", sep = "")), 
  #      subtitle = expression(paste(alpha,"">="0", sep = ""))) +
  scale_color_manual(values=cbbPalette[4:5], 
                     labels = c("Not suspected outliers","Suspected outliers"))

par(mfrow=c(1,1))

ggarrange(ggplot(data) + 
  geom_qq(aes(sample = m), color = cbbPalette[3], size = 2) + 
  geom_qq_line(aes(sample = m), linetype = 2) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=14), 
        legend.text=element_text(size=14)) + 
  ylab("Sample quantiles") +
  xlab("Theoretical quantiles"), ggplot(data[data$m <= 0.7, ]) +
  geom_qq(aes(sample = m), color = cbbPalette[4], size = 2) + 
  geom_qq_line(aes(sample = m), linetype = 2) + 
  theme(legend.position = "bottom",
        legend.background = element_blank(),
        legend.key = element_blank(),
        panel.background = element_rect(colour = 'black', fill = "white"),
        panel.grid.major = element_line(colour = "gray75", linetype = 3),
        panel.grid.minor = element_line(colour = "gray75", linetype = 3), 
        legend.title=element_text(size=14), 
        legend.text=element_text(size=14)) + 
  ylab("Sample quantiles") +
  xlab("Theoretical quantiles"), ncol = 2, nrow = 1, 
  common.legend = TRUE, legend="bottom")


data<-(data-mean(data))/sd(data)
qqnorm(data, pch=20, main="", xlim=c(-3, 3), ylim=c(-3, 3))
abline(h=0, v=0, lty=2)
abline(a=0, b=1, lty=3, lwd=3, col="RED")
legend("topleft", legend="y=x line.", lty=3, lwd=3, col="RED", bty="n", cex=1.2)

data<-c(0.553, 0.570, 0.576, 0.601, 0.606, 0.606, 0.609, 0.611, 0.615, 0.628,
        0.654, 0.662, 0.668, 0.670, 0.672, 0.690, 0.693, 0.749, 0.844, 0.933)
data<-data[data<0.7]
data<-(data-mean(data))/sd(data)
qqnorm(data, pch=20, main="", xlim=c(-3, 3), ylim=c(-3, 3))
abline(h=0, v=0, lty=2)
abline(a=0, b=1, lty=3, lwd=3, col="RED")
legend("topleft", legend="y=x line.", lty=3, lwd=3, col="RED", bty="n", cex=1.2)

pp<-sample(wesanderson::wes_palette("Darjeeling1", 5, "continuous"))

plot(density(data[,1]),
     lty=1, 
     lwd=3, 
     xlab="x", 
     ylim=c(0, dnorm(mean(data[,1]), mean(data[,1]), sd(data[,1]))+5),
     main="")



#MLE
f<-function(x){
  dnorm(x, 
        mean(data[,1]), 
        sd(data[,1]))
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[1],
      lwd=3, 
      lty=2)

# #dpd 0.05
# op<-dpd.finder(data, 0.05)
# f<-function(x){
#   dnorm(x, 
#         op[1], 
#         op[2])
# }
# curve(f, 
#       from=min(data[,1])-0.07, 
#       to=1, 
#       add=TRUE, 
#       col=pp[2],
#       lwd=3, 
#       lty=3)

#dpd 0.3
op<-dpd.finder(data, 0.3)
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[2],
      lwd=3, 
      lty=3)

#dpd 0.6
op<-dpd.finder(data, 0.6)
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[3],
      lwd=3, 
      lty=4)



# #dpd 0.75
# op<-dpd.finder(data, 0.625)
# f<-function(x){
#   dnorm(x,
#         op[1],
#         op[2])
# }
# curve(f,
#       from=min(data[,1])-0.07,
#       to=1,
#       add=TRUE,
#       col=pp[2],
#       lwd=3,
#       lty=6)

#dpd 1
op<-dpd.finder(data, 1)
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[4],
      lwd=3, 
      lty=5)

#MLE+D
op<-c(mean(data[data[,1]<=0.75,1]), 
      sd(data[data[,1]<=0.75,1]))
f<-function(x){
  dnorm(x, 
        op[1], 
        op[2])
}
curve(f, 
      from=min(data[,1])-0.07, 
      to=1, 
      add=TRUE, 
      col=pp[5],
      lwd=3, 
      lty=5)

points(y=rep(0, length(data[,1])), x=data[,1], pch=20, cex=1.5)


legend(x="topright", 
       legend=c("Kernel-based", 
                "MLE",
                "DPD 0.30",
                "DPD 0.60",
                "L2",
                "MLE+D"), 
       col=c("BLACK", pp[1], pp[2], pp[3], pp[4], pp[5]), 
       lty=c(1:6), 
       lwd=3, 
       bty="n", 
       cex=1, 
       y.intersp = 0.5)


      

op <- rbind(c(mean(data$m), sd(data$m)), 
            dpd.finder(data, 0.3), 
            dpd.finder(data, 0.6), 
            dpd.finder(data, 1), 
            c(mean(data[data$m<0.7,1]), sd(data[data$m<0.7,1])))

x = data$m

d <- data.frame(curve = as.factor(rep(c(1, 2, 3, 4, 5, 6), each = length(density(x)$x))), 
                y = c(density(x)$y, 
                      sapply(density(x)$x, dnorm, mean = op[1,1], sd = op[1,2]), 
                      sapply(density(x)$x, dnorm, mean = op[2,1], sd = op[2,2]), 
                      sapply(density(x)$x, dnorm, mean = op[3,1], sd = op[3,2]), 
                      sapply(density(x)$x, dnorm, mean = op[4,1], sd = op[4,2]), 
                      sapply(density(x)$x, dnorm, mean = op[5,1], sd = op[5,2])), 
                x = rep(density(x)$x, times = 6))


ggplot(d, aes(x = x, y= y, color = curve, group = curve, linetype = curve)) + 
  geom_line(size = 1) + 
  labs(color = expression(Curve), linetype = expression(Curve)) + 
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
  scale_colour_manual(values=cbbPalette[1:7], 
                      labels = c("Kernel","MLE", "DPD(0.3)", "DPD(0.6)", "L2", "MLE+D")) +
  scale_linetype_manual(values=c(1:7), 
                        labels = c("Kernel","MLE", "DPD(0.3)", "DPD(0.6)", "L2", "MLE+D")) 





