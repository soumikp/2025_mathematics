

1/eigen(m, only.values = TRUE)$values[1] 

theta.tilde <- par

(theta.tilde[2]*sqrt(beta + 1)*((2*beta + 1)^(1.5))*((2*pi)^(beta/2)))/((beta + 1)^3)


sd1 <- mean((data[,1] - mean(data[,1]))^2)
sd2 <- mean((data[,1] - 0.618)^2)

p.val[1] <- pchisq(20*log(sd2/sd1), 1, lower.tail=FALSE)

pal <- wesanderson::wes_palette("Darjeeling1")

#index <- which(points > min(points) & points<=0.4)

plot(x=xx, y=pp, type="l", 
     col = pal[2], 
     pch=20, 
     lwd=2, 
     xlab=expression(beta), 
     ylab="p-value of EWDTS")

abline(v = (xx[2]), 
       h = 0.05, 
       col= pal[1], 
       lwd = 2,
       lty = 3)
axis(3, at = round(xx[2], 3))


