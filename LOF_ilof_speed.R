
library(ggplot2)
library("viridis")

library(FNN)

library(DescTools)
library(dbscan)

# try until 1000
a <- seq(50, 1000, 10)
b <- c <- d <- e <- f <- rep(NA, length(a))

for (i in 1:length(a)) {
  print(i)
  
  trial_data <- matrix(rnorm(a[i]*2), nrow = a[i])
  all_data <- matrix(rnorm(a[i]*2), nrow = a[i])
  sample_rows <- sample(1:a[i], a[i]/2)
  first_half <- all_data[sample_rows, ]
  second_half <- all_data[-sample_rows, ] 
  
  print(system.time(ilof_fun(lof_fun(first_half, 10), second_half, 10)))
  
  # my ilof
  b[i] <- system.time(ilof_fun(lof_fun(first_half, 10), second_half, 10))[3]
  # my lof
  c[i] <- system.time({lof_fun(first_half, 10) 
                      lof_fun(rbind(first_half, second_half), 10)})[3]
  
  d[i] <- system.time({Rlof::lof(first_half, 10)
                      lof(rbind(first_half, second_half), 10)})[3]
  
  e[i] <- system.time({DescTools::LOF(first_half, 10)
                       DescTools::LOF(rbind(first_half, second_half), 10)})[3]
  
  f[i] <- system.time({dbscan::lof(first_half, 10)
                       dbscan::lof(rbind(first_half, second_half), 10)})[3]
}

res2 <- data.frame(a = a, b = b, c = c, d = d, e = e, f = f)

ggplot(res2) + 
  geom_line(aes(a, b, color = "my ilof")) + # my ilof 
  geom_line(aes(a, c, color = "my lof")) + # my lof
  geom_line(aes(a, d, color = "rlof")) + # rlof
  geom_line(aes(a, e, color = "DescTools")) + # DescTools
  geom_line(aes(a, f, color = "dbscan")) + # dbscan
  ggtitle("(I)LOF functions runtimes") + 
  xlab("Number of data points") + 
  ylab("Time taken (s)") + 
  scale_color_manual(name = "Function",
                     breaks = c("my ilof", "my lof", "rlof", "DescTools", "dbscan"),
                     values = c("my ilof" = "blue", "my lof" = "purple", 
                                "rlof" = "lightgreen", 
                                "DescTools" = "green", 
                                "dbscan" = "darkgreen")
                     )
