# Reproduces the panels of Figure 1 / Figure 2 in the thesis from the saved power results.
# Run from the repository root: Rscript figures/F1.R
library(ggplot2)
library(scales)

########################################## fix cluster size #########

## p0:0.03 p1:0.05 rho: 0.01, K=200 , I:15,20,25,30,35
data <- data.frame(`Number of clusters per arm`=c(15,20,25,30,35,40),
                   `Cluster Size`=c(200,200,200,200,200,200))

data <- rbind(data,data,data)

`Maximum Likelihood` <- c(0.5773956, 0.7014589, 0.7945543, 0.8616758, 0.9085834, 0.9405469)
`Normal Approximation` = c(0.6289363 , 0.7527347, 0.8401535, 0.8992224, 0.9377921, 0.9622909)
`Average Simulation`=c(0.6115, 0.7189, 0.8097, 0.8756, 0.9153, 0.9443)

vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",6),rep("Normal Approximation",6),  rep("Average Simulation",6))

p1 <- ggplot(data, aes(x = Number.of.clusters.per.arm, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.55, 1)) +
  scale_x_continuous(breaks =c(15,20,25,30,35,40)) +
  xlab("Number of clusters (per arm)") +
  ylab("Power (%)") + theme(legend.position="none")


pdf("figures/F1_(A).pdf", width=6, height=5)
p1
dev.off()

## p0:0.03 p1:0.07 rho: 0.02, K=130 , I:8,12,16,20,24
data <- data.frame(`Number of clusters per arm`=c(8,12,16,20,24),
                   `Cluster Size`=c(130,130,130,130,130))

data <- rbind(data,data,data)

`Maximum Likelihood` <- c(0.5773956, 0.7056536, 0.823187, 0.8976734, 0.9425489)
`Normal Approximation` = c(0.6289363 , 0.7765466, 0.8812875, 0.9396976, 0.9704509)
`Average Simulation`=c(0.58433, 0.7342, 0.8312, 0.8992,  0.9437)
vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",5),rep("Normal Approximation",5),  rep("Average Simulation",5))

p2 <- ggplot(data, aes(x = Number.of.clusters.per.arm, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.55, 1)) +
  scale_x_continuous(breaks =c(8,12,16,20,24)) +
  xlab("Number of clusters (per arm)") +
  ylab("Power (%)") + theme(legend.position="none")


pdf("figures/F1_(B).pdf", width=6, height=5)
p2
dev.off()

## p0:0.05 p1:0.03 rho: 0.01, K=200 , I:10,15,20,25,30
data <- data.frame(`Number of clusters per arm`=c(10,15,20,25,30),
                   `Cluster Size`=c(200,200,200,200,200))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c(0.5270207, 0.6996584, 0.8179518, 0.8936276, 0.939675)
`Normal Approximation` = c(0.4638005 , 0.6289363, 0.7527347 , 0.8401535, 0.8992224)
`Average Simulation`=c(0.5667, 0.7279, 0.8355, 0.8966,  0.944)
vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",5),rep("Normal Approximation",5),  rep("Average Simulation",5))

p3 <- ggplot(data, aes(x = Number.of.clusters.per.arm, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.45, 1)) +
  scale_x_continuous(breaks =c(8,12,16,20,24,28)) +
  xlab("Number of clusters (per arm)") +
  ylab("Power (%)") + theme(legend.position="none")


pdf("figures/F1_(C).pdf", width=6, height=5)
p3
dev.off()

## p0:0.10 p1:0.07 rho: 0.01, K=100 , I:20,22,24,26,28,30
data <- data.frame(`Number of clusters per arm`=c(20,22,24,26,28,30),
                   `Cluster Size`=c(100,100,100,100,100,100))
data <- rbind(data,data,data)

`Maximum Likelihood` <- c(0.7063299, 0.746924, 0.7827612, 0.814204, 0.8416372, 0.8654507)
`Normal Approximation` = c(0.6754378, 0.7166242, 0.7534736, 0.7862607, 0.8152519, 0.840789)
`Average Simulation`=c(0.7243, 0.7571, 0.7988, 0.8257, 0.8417, 0.8704)
vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",6),rep("Normal Approximation",6),  rep("Average Simulation",6))

p4 <- ggplot(data, aes(x = Number.of.clusters.per.arm, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.65, 1)) +
  scale_x_continuous(breaks =c(20,22,24,26,28,30)) +
  xlab("Number of clusters (per arm)") +
  ylab("Power (%)") + theme(legend.position="none")

pdf("figures/F1_(D).pdf", width=6, height=5)
p4
dev.off()

## p0:0.40 p1:0.50 rho: 0.02, K=100 , I:8,10,12,14,16,18,20
data <- data.frame(`Number of clusters per arm`=c(8,10,12,14,16,18,20),
                   `Cluster Size`=c(100,100,100,100,100,100,100))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c(0.6371141, 0.7335149, 0.8078632, 0.863635, 0.904538, 0.9339762,0.9548259)
`Normal Approximation` = c(0.6482951, 0.7444043, 0.8177313, 0.8721143, 0.9115294, 0.9395528,0.9591537)
`Average Simulation`=c(0.6783, 0.7706, 0.8248, 0.8777, 0.9047, 0.9392,0.9602)
vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",7),rep("Normal Approximation",7),  rep("Average Simulation",7))

p5 <- ggplot(data, aes(x = Number.of.clusters.per.arm, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.60, 1)) +
  scale_x_continuous(breaks =c(8,10,12,14,16,18,20)) +
  xlab("Number of clusters (per arm)") +
  ylab("Power (%)") + theme(legend.position="none")

pdf("figures/F1_(E).pdf", width=6, height=5)
p5
dev.off()

## p0:0.30 p1:0.20 rho: 0.01, K=30 , I:8,12,16,20,24
data <- data.frame(`Number of clusters per arm`=c(8,12,16,20,24),
                   `Cluster Size`=c(30,30,30,30,30))
data <- rbind(data,data,data)
`Maximum Likelihood` <- c(0.6479838, 0.70905, 0.8261315, 0.9650157, 0.94414)
`Normal Approximation` = c(0.6482951 , 0.6990228, 0.8173939, 0.9585967, 0.9393654)
`Average Simulation`=c(0.5752, 0.7321, 0.8378, 0.9058, 0.9477)
vec <- c(`Maximum Likelihood`,`Normal Approximation`,`Average Simulation` )
data$Power <- vec
data$Category <- c( rep("Maximum Likelihood",5),rep("Normal Approximation",5),  rep("Average Simulation",5))
p6 <- ggplot(data, aes(x = Number.of.clusters.per.arm, y = Power , color = Category , linetype = Category)) +   # Draw ggplot2 scatterplot with smooth curve
  geom_smooth(se = FALSE, method = "loess",formula = y ~ x, linewidth = 0.5 , span = 2) +
  theme_classic() + 
  scale_y_continuous(labels = percent, 
                     limits = c(0.55, 1)) +
  scale_x_continuous(breaks =c(8,12,16,20,24)) +
  xlab("Number of clusters (per arm)") +
  ylab("Power (%)") + theme(legend.position="none")

pdf("figures/F1_(F).pdf", width=6, height=5)
p6
dev.off()







