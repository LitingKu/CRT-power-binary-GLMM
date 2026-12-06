# Reproduces the panels of Figure 1 / Figure 2 in the thesis from the saved power results.
# Run from the repository root: Rscript figures/F2.R
library(ggplot2)
library(scales)

## p0:0.03 p1:0.05 rho: 0.01, I:30, K=50, 70, 110, 200,250
data <- data.frame(`Number of clusters per arm`=c(30,30,30,30,30),
                   `Cluster Size`=c(50, 70, 110, 200,250))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c(0.5926474, 0.6787314, 0.7750173 , 0.8616758, 0.8839626)
`Normal Approximation` = c(0.6303854 , 0.7215178, 0.8189778, 0.8992224, 0.9177279)
`Average Simulation`=c(0.6073, 0.6954,  0.7894, 0.8732, 0.8881)

vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",5),rep("Normal Approximation",5),  rep("Average Simulation",5))

p1 <- ggplot(data, aes(x = Cluster.Size, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 1.5) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.55, 1)) +
  scale_x_continuous(breaks =c(50,100,150,200,250)) +
  xlab("Cluster Size") +
  ylab("Power (%)") + theme(legend.position="none")


pdf("figures/F2_(A).pdf", width=6, height=5)
p1
dev.off()

## p0:0.07 p1:0.10 rho: 0.01, I:20, K=100, 150,170,200,250,270,300,400,500
data <- data.frame(`Number of clusters per arm`=c(20,20,20,20,20,20,20,20,20),
                   `Cluster Size`=c(100, 150,170,200,250,270,300,400,500))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c(0.6414038,0.716, 0.735, 0.758, 0.78556, 0.7926753, 0.803, 0.827, 0.846)
`Normal Approximation` = c(0.6754378 ,0.753, 0.773, 0.796, 0.8220808, 0.829984, 0.84, 0.862, 0.875)
`Average Simulation`=c(0.6589,0.7286, 0.7472, 0.7774, 0.8014, 0.8081, 0.8156, 0.8339, 0.8501)
vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",9),rep("Normal Approximation",9),  rep("Average Simulation",9))

p2 <- ggplot(data, aes(x = Cluster.Size, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.60, 1)) +
  scale_x_continuous(breaks =c(100,200,300,400,500)) +
  xlab("Cluster Size") +
  ylab("Power (%)") + theme(legend.position="none")


pdf("figures/F2_(B).pdf", width=6, height=5)
p2
dev.off()

## p0:0.05 p1:0.03 rho: 0.01, I:30, K=50, 60,80,100,120,150
data <- data.frame(`Number of clusters per arm`=c(30,30,30,30,30,30),
                   `Cluster Size`=c(50, 60,80,100,120,150))
data <- rbind(data,data,data)

`Maximum Likelihood` <- c(0.655656, 0.7115072, 0.7903537, 0.8412357, 0.8755064, 0.9088407)
`Normal Approximation` = c(0.6303854 ,0.6813347, 0.7536662, 0.8011662, 0.8339479, 0.8669404)
`Average Simulation`=c(0.6755, 0.7322, 0.81207, 0.85532, 0.88473, 0.91632)

vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",6),rep("Normal Approximation",6),  rep("Average Simulation",6))

p3 <- ggplot(data, aes(x = Cluster.Size, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.6, 1)) +
  scale_x_continuous(breaks =c(60,80,100,120,140)) +
  xlab("Cluster Size") +
  ylab("Power (%)") + theme(legend.position="none")
pdf("figures/F2_(C).pdf", width=6, height=5)
p3
dev.off()


## p0:0.10 p1:0.07 rho: 0.01, I:20 , K=80, 100, 150, 200, 250, 300
data <- data.frame(`Number of clusters per arm`=c(20,20,20,20,20,20),
                   `Cluster Size`=c(80,100, 150, 200, 250, 300))
data <- rbind(data,data,data)

`Maximum Likelihood` <- c( 0.6509414 ,0.7063299 ,0.7903527 , 0.8357469, 0.8633962, 0.881721)
`Normal Approximation` = c(0.6245738, 0.6754378 ,0.7530544 , 0.7956613, 0.8220808, 0.8398879)
`Average Simulation`=c( 0.6695, 0.7243, 0.8035, 0.8423, 0.8710, 0.8901)

vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",6),rep("Normal Approximation",6),  rep("Average Simulation",6))

p4 <- ggplot(data, aes(x = Cluster.Size, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.6, 1)) +
  scale_x_continuous(breaks =c(100, 150, 200, 250, 300)) +
  xlab("Cluster Size") +
  ylab("Power (%)") + theme(legend.position="none")
pdf("figures/F2_(D).pdf", width=6, height=5)
p4
dev.off()

## p0:0.40 p1:0.50 rho: 0.02, I:10 , K=50, 100, 200, 250, 300
data <- data.frame(`Number of clusters per arm`=c(10,10,10,10,10),
                   `Cluster Size`=c(50, 100, 200, 250, 300))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c( 0.6118695 ,0.7335149 ,0.8059997  , 0.8212531, 0.8320488)
`Normal Approximation` = c(0.6218016, 0.7444043 ,0.816714 , 0.8317163, 0.8417547)
`Average Simulation`=c( 0.65124, 0.7706, 0.8281, 0.8405, 0.849)

vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",5),rep("Normal Approximation",5),  rep("Average Simulation",5))

p5 <- ggplot(data, aes(x = Cluster.Size, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 1.5) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.6, 1)) +
  scale_x_continuous(breaks =c(50, 100,150, 200, 250, 300)) +
  xlab("Cluster Size") +
  ylab("Power (%)") + theme(legend.position="none")
pdf("figures/F2_(E).pdf", width=6, height=5)
p5
dev.off()


## p0:0.30 p1:0.20 rho: 0.01, I:10 , K=20, 30, 50, 70, 100
data <- data.frame(`Number of clusters per arm`=c(10,10,10,10,10),
                   `Cluster Size`=c(20, 30, 50, 70, 100))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c( 0.5662315 ,0.7099787  ,0.8601979  , 0.924758, 0.9645891)
`Normal Approximation` = c(0.5680341, 0.7078479  ,0.853507 , 0.9171072 , 0.9577664)
`Average Simulation`=c( 0.5815, 0.7208,0.8729, 0.9319, 0.9676)

vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",5),rep("Normal Approximation",5),  rep("Average Simulation",5))

p6 <- ggplot(data, aes(x = Cluster.Size, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 1.05) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.55, 1)) +
  scale_x_continuous(breaks =c(20, 40, 60, 80, 100)) +
  xlab("Cluster Size") +
  ylab("Power (%)") + theme(legend.position="none")
pdf("figures/F2_(F).pdf", width=6, height=5)
p6
dev.off()



