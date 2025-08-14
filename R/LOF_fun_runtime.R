library(ggplot2)
library("viridis")

a <- seq(50, 1000, 50)
b <- c <- d <- rep(NA, length(a))

for (i in 1:length(a)) {
  print(i)
  trial_data <- matrix(rnorm(a[i]*2), nrow = a[i])
  b[i] <- system.time(lof_fun(trial_data, 10))
  c[i] <- system.time(lof(trial_data, 10, cores = 1))
  d[i] <- system.time(lof(trial_data, 10))
}

res <- data.frame(a = a, b = b, c = c, d = d)

ggplot(res) + 
  geom_line(aes(a, b), col = "blue") + # mine 
  geom_line(aes(a, c), col = "pink") + 
  geom_line(aes(a, d), col = "purple") + 
  scale_color_viridis(option = "C") + 
  ggtitle("LOF functions runtimes") + 
  xlab("Number of data points") + 
  ylab("Time taken (s)")
