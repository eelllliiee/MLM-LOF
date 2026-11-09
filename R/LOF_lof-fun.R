# local outlier factor algorithm

#' Title
#'
#' @param data The data (a matrix of numerical values)
#' @param minpts Neighbourhood size k (an integer)
#'
#' @return A list with:
#' \describe{
#'  \item{points}{The initial data}
#'  \item{neighbours}{A matrix indicating whether the point in column j is within the k-nearest neighbours of the point in row i (1) or not (0)}
#'  \item{k_distances}{A vector of the k-distances for each point: how far away from the point p is the k-th nearest point to p?
#'  \item{reach-distances}{A matrix giving the reach-distance from the point in row i to the point in column j. This is defined as the maximum of the Euclidean distance between the points and the k-distance of the destination point.}
#'  \item{local reachability densities}{A vector of the local reachability density of each point: the inverse of the average reach-distance from the point to its nearest neighbours.}
#'  \item{local outlier factors}{A vector of the LOF scores of each point: the average ratio of k-neighbouring LRDs to the point's LRD.}
#' }
#' @export
#'
#' @references M.M. Breunig, H.P. Kriegel, R.T. Ng and J. Sander. LOF: Identifying Density Based Local Outliers, In Proceedings of the ACM SIGMOD Conference, Dallas, TX, May 2000.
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

