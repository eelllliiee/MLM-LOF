set.seed(388)

all_data <- matrix(rnorm(20), nrow = 10)
# all_data <- matrix(sample(1:20, 20), nrow = 10)
all_data
sample_rows <- sample(1:10, 5)
sample_rows
first_half <- all_data[sample_rows, ]
first_half
second_half <- all_data[-sample_rows, ] 
second_half

lof_results <- lof_fun(rbind(first_half, second_half), 3)
ilof_results <- ilof_fun(lof_fun(first_half, 3), second_half, 3)

# global 

all.equal(lof_results, ilof_results)

# details 

lof_results$points # ok 
ilof_results$points
all.equal(lof_results$points,ilof_results$points )

lof_results$neighbours #ok 
ilof_results$neighbours
all.equal(lof_results$neighbours,ilof_results$neighbours )

lof_results$k_distances # ok 
ilof_results$k_distances
all.equal(lof_results$k_distances,ilof_results$k_distances )

lof_results$`reach-distances` # not ok 
ilof_results$`reach-distances`
lof_results$`reach-distances` == ilof_results$`reach-distances`
all.equal(lof_results$`reach-distances`, ilof_results$`reach-distances`)

lof_results$`local reachability densities` # not ok. points 2, 3 
ilof_results$`local reachability densities`
lof_results$`local reachability densities` == ilof_results$`local reachability densities`
all.equal(lof_results$`local reachability densities`, ilof_results$`local reachability densities`)

lof_results$`local outlier factors` # not ok 
ilof_results$`local outlier factors`
lof_results$`local outlier factors` == ilof_results$`local outlier factors`
all.equal(lof_results$`local outlier factors`, ilof_results$`local outlier factors`)

all.equal(lof_results, ilof_results)


#### try many times to check results correct each time #####

count1 <- 0 
count2 <- 0 
for (i in 1:100) {
  print(i)
  all_data <- matrix(rnorm(400), nrow = 200)
  sample_rows <- sample(1:200, 100)
  first_half <- all_data[sample_rows, ]
  second_half <- all_data[-sample_rows, ] 
  lof_results <- lof_fun(rbind(first_half, second_half), 10)
  ilof_results <- ilof_fun(lof_fun(first_half, 10), second_half, 10)
  if (all.equal(lof_results, ilof_results)) {
    count1 = count1 + 1 
  } 
  if(all.equal(lof(rbind(first_half, second_half), 10), ilof_results$`local outlier factors`)) {
    count2 = count2 + 1
  } 
}
print(paste(count1, "/100"))
print(paste(count2, "/100"))