###
### Weighted unpaired OODA permutation test.
###
### data columns must be ordered as group 1 followed by group 2.
### n1 and n2 are the group sizes.
###

permutationPvalueUnpaired <- function(data, numPerms, n1, n2,
                                      plot=FALSE,
                                      title="",
                                      labels=c("Group 1", "Group 2"),
                                      enableMC=FALSE,
                                      cores=3) {
    if (ncol(data) != (n1 + n2)) {
        stop("ncol(data) must equal n1 + n2")
    }

    gstarG1 <- getMLEandLoglike(data[, 1:n1])$mleTree
    gstarG2 <- getMLEandLoglike(data[, (n1 + 1):(n1 + n2)])$mleTree
    observedDistance <- sqrt(sum((gstarG1 - gstarG2)^2))

    permDistanceOne <- function() {
        perm <- sample(1:(n1 + n2), n1, replace=FALSE)
        g1 <- getMLEandLoglike(data[, perm])$mleTree
        g2 <- getMLEandLoglike(data[, setdiff(1:(n1 + n2), perm)])$mleTree
        sqrt(sum((g1 - g2)^2))
    }

    if (!enableMC) {
        permDistances <- rep(NA, numPerms)
        for (i in 1:numPerms) {
            permDistances[i] <- permDistanceOne()
        }
    } else {
        require(doParallel)
        cl <- makeCluster(cores)
        registerDoParallel(cl)
        permDistances <- foreach(i=1:numPerms, .combine=c,
                                 .export=c("getMLEandLoglike", "data", "n1", "n2")) %dopar% {
            perm <- sample(1:(n1 + n2), n1, replace=FALSE)
            g1 <- getMLEandLoglike(data[, perm])$mleTree
            g2 <- getMLEandLoglike(data[, setdiff(1:(n1 + n2), perm)])$mleTree
            sqrt(sum((g1 - g2)^2))
        }
        stopCluster(cl)
    }

    pvalue <- sum(permDistances >= observedDistance) / numPerms

    if (plot) {
        data2 <- cbind(data[, 1:(n1+n2)], gstarG1, gstarG2)
        loc <- cmdscale(dist(t(data2)), k=2)
        plot(loc, xlab="MDS 1", ylab="MDS 2",
             col=c(rep("red", n1), rep("blue", n2), "red", "blue"),
             pch=c(rep(16, n1+n2), 17, 17),
             cex=c(rep(1, n1+n2), 2, 2),
             main=title)
        legend("bottomright", labels, pch=16, col=c("red", "blue"))
    }

    return(list(pvalue=pvalue,
                gstarG1=gstarG1,
                gstarG2=gstarG2,
                observedDistance=observedDistance,
                permDistances=permDistances))
}
