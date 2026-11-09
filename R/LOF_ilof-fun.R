# incremental local outlier factor algorithm

#' Title
#'
#' @param previous Results from running LOF (or ILOF) on previous data (a list)
#' @param new New data (a matrix of numerical values)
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
#'
#' ' @references
#' M.M. Breunig, H.P. Kriegel, R.T. Ng and J. Sander. LOF: Identifying Density Based Local Outliers, In Proceedings of the ACM SIGMOD Conference, Dallas, TX, May 2000.
#' D. Pokrajac, A. Lazarevic, L.J. Latecki. Incremental Local Outlier Detection for Data Streams, EEE Symposium on Computational Intelligence and Data Mining (CIDM), April 2007.
#'
#' @examples ilof_fun(lof_fun(matrix(runif(100*2), nrow = 100), 10),
#'  matrix(runif(100*2), nrow = 100), 10)
#'
#' @export
ilof_fun <- function(previous, new, minpts) {

  updated_data <- previous$points # points
  updated_knns <- previous$neighbours # k-nearest neighbours
  updated_kds <- previous$k_distances # k-distances
  updated_rds <- previous$`reach-distances` # reach-distances
  updated_lrds <- previous$`local reachability densities`
  updated_lofs <- previous$`local outlier factors`

  ##### phase 1: insertion #####

  # append new points to old points
  updated_data <- rbind(updated_data, new)
  no_new <- nrow(updated_data) # how many points now
  no_old <- no_new - nrow(new) # how many points previously

  # retrieve/update knns and k-distances for all points
  knn_results <- FNN::get.knnx(data = updated_data,
                          query = updated_data,
                          k = minpts + 1)
  updated_knns <- knn_results$nn.index[ , -1] # store knns
  updated_kds <- knn_results$nn.dist[ , minpts + 1] # store kds

  # new distances between points & update matrix of reach-distances
  # only update reach distances TO new points (because previously unknown)
  # adjustments based on impact of new point made later
  updated_rds <- distances <- as.matrix(stats::dist(updated_data))
  updated_rds[1:no_old, 1:no_old] <- previous$`reach-distances`
  # ^ set up such that we keep all old rds values,
  # and for new points we set rds to be euclidean distances for now

  c1 <- rep((no_old + 1):no_new, each = ncol(updated_knns))
  c2 <- as.vector(t(updated_knns[(no_old + 1):no_new, ]))
  neighs <- cbind(c2, c1)
  for (i in 1:nrow(neighs)) {
    pair <- neighs[i,]
    updated_rds[pair[1], pair[2]] <- updated_kds[pair[2]]
  }

  ##### phase 2: corrections #####

  # find all reverse neighbours of new points
  # ie rows of knn that have index of new points in them
  # [ ,1] is to get first column of result (row-column)
  # unique to find unique rows, sort to get in order
  rknns <- sort(unique(which(matrix(updated_knns %in% ((no_old + 1):no_new), dim(updated_knns)), arr.ind = T)[ ,1]))

  # k-distances have already been updated

  # updating reach-distances for all rknns and points in their neighbourhood
  update_rd <- rknns

  # for each affected point make the reach-distances to that point the euclidean distances
  updated_rds[ , update_rd] <- distances[ , update_rd]
  # then for each point whose k-distance changes
  c1 <- rep(update_rd, each = ncol(updated_knns))
  c2 <- as.vector(t(updated_knns[update_rd, ])) # find its neighbours
  grid1 <- cbind(c1, c2)

  #a <- system.time({
  for (rownum in 1:nrow(grid1)) {
    row <- grid1[rownum, ]
    updated_rds[row[2], row[1]] <- updated_kds[row[1]]
    # if (row[1] %in% updated_knns[row[2], ]) {
      # update_rd <- c(update_rd, row[2])
    # }
  }
  #})
  #print(a)

  #b <- system.time({
  # make grid 2
  # neighbours of reverse neighbours
  neigh_rn <- rep(unique(grid1[, 2]), each = ncol(updated_knns))
  # their neighbours
  n_neigh_rn <- as.vector(t(updated_knns[unique(grid1[, 2]), ]))
  # grid of swapped pairs
  grid2 <- data.frame(cbind(n_neigh_rn, neigh_rn))
  names(grid2) <- c("c1", "c2")
  # mutual neighbours (ie j is neighbour of i and i is neighbour of j)
  common <- merge(data.frame(grid1), data.frame(grid2))
  update_rd <- c(update_rd, common[, 2]) # keep j
  #})
  #print(b)

  # updating local reachability densities for all affected points
  update_lrd <- sort(unique(update_rd))
  for (i in update_lrd) {
    updated_lrds[i] <- mean(updated_rds[i, updated_knns[i, ]])^(-1)
    update_lrd <- c(update_lrd, which(updated_knns == i, arr.ind = T)[ , 1])
  }

  # updating local outlier factors for all affected points
  update_lof <- sort(unique(update_lrd))
  for(i in update_lof) {
    updated_lofs[i] <- mean(updated_lrds[updated_knns[i, ]])/updated_lrds[i]
  }

  return(list("points" = updated_data,
              "neighbours" = updated_knns,
              "k_distances" = updated_kds,
              "reach-distances" = updated_rds,
              "local reachability densities" = updated_lrds,
              "local outlier factors" = updated_lofs
              )
         )
}

