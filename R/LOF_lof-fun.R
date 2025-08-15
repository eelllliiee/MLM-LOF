# local outlier factor algorithm

#' Title
#'
#' @param data The data (a matrix)
#' @param minpts Neighbourhood size (an integer)
#'
#' @return A list
#' @export
#'
#' @examples lof_fun(matrix(runif(100*2), nrow = 100), 10)

lof_fun <- function(data, minpts) {

  # retrieves k-nearest neighbours including itself
  knn_results <- FNN::get.knnx(data = data, query = data, k = minpts + 1)

  # for each point get k-distance neighbourhood
  knns <- knn_results$nn.index[ , -1] # minus point itself
  # for each point get k-distance
  kds <- knn_results$nn.dist[ , minpts + 1] # k-th column of distances(they are in order of smallest to largest)

  # grid of points and every possible other point
  pts <- expand.grid(1:nrow(data), 1:nrow(data))

  # for each pair of points (1, 2) get reach-distance(1, 2)
  # set matrix of reach-distances as matrix of distances
  rds <- as.matrix(stats::dist(data))
  c1 <- rep(1:nrow(knns), each = ncol(knns)) # points (left)
  c2 <- as.vector(t(knns)) # points (right) in neighbourhood of left
  neighs <- cbind(c2, c1) # every neighbour combination
  for (i in 1:nrow(neighs)) {
    pair <- neighs[i,]
    rds[pair[1], pair[2]] <- kds[pair[2]]
  }

  # for each point get local reachability density
  lrds <- rep(NA, nrow(data))
  for (i in 1:nrow(data)) {
    lrds[i] <- mean(rds[i, knns[i, ]])^(-1)
  } # take inverse of mean of reach-distance from the point to each of its k-distance neighbours

  # for each point get LOF
  lofs <- rep(NA, nrow(data))
  for (i in 1:nrow(data)) {
    lofs[i] <- mean(lrds[knns[i, ]])/lrds[i]
  } # take the average local reachability density of every k-distance neighbour of the point,
    # then divide by the local reachability density of the point

  return(list("points" = data,
              "neighbours" = knns,
              "k_distances" = kds,
              "reach-distances" = rds,
              "local reachability densities" = lrds,
              "local outlier factors" = lofs
              )
         )
}

