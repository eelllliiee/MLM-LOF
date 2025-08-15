
library(Rlof)
library(ggplot2)

set.seed(234)

#### speed and n #####

# sizes <- seq(100, 1500, 10) 
# sizes <- seq(100, 10000, 100) 
sizes <- seq(100, 15000, 500) # number of points 
times_n <- rep(NA, length(sizes))

for (i in 1:length(sizes)) { 
  print(sizes[i])
  datapts <- matrix(rnorm(sizes[i]*2), ncol = 2)
  times_n[i] <- system.time(lof_fun(datapts, 20))
}
speed_n_lof <- data.frame(n = sizes, time = times_n)

ggplot(speed_n_lof, aes(n, time)) + 
  geom_point(size = 1) + 
  ggtitle("LOF algorithm speed") + 
  xlab("Number of points (two-dimensional)") + 
  ylab("Time taken (s)")

## quadratic trend 

quad_fit <- lm(time ~ n + I(n^2), data = speed_n_lof)
summary(quad_fit)
plot(residuals(quad_fit))
pred_quad <- data.frame(time_pred = predict(quad_fit, speed_n_lof), 
                        n_pred = speed_n_lof$n)

ggplot(speed_n_lof, aes(n, time)) + 
  geom_point(size = 1) + 
  geom_line(color = "red", data = pred_quad, aes(n_pred, time_pred)) + 
  ggtitle("LOF algorithm speed") + 
  xlab("Number of points (two-dimensional)") + 
  ylab("Time taken (s)")


##### speed and dimensions #####

n <- 1000 
d <- seq(1, 50)
times_d <- times_d_mine <- rep(NA, length(d))
for (i in 1:length(d)) {
  print(d[i])
  datapts <- matrix(rnorm(n*d[i]), ncol = d[i])
  times_d[i] <- system.time(lof(datapts, 20))
  times_d_mine[i] <- system.time(lof_fun(datapts, 20))
}

speed_d_lof <- data.frame(d = d, time = times_d, time_mine = times_d_mine)

ggplot(speed_d_lof) + 
  geom_point(size = 1, aes(d, times_d)) + 
  geom_point(size = 1, aes(d, times_d_mine), colour = "red") + 
  ggtitle("LOF algorithm speed") + 
  xlab("Dimension of points (n = 1000)") + 
  ylab("Time taken (s)")
