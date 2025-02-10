# ========================================================================================
# Multivariate Analysis Function
# Author: Varun
#
# Description:
#   Explores relationships between variables in the training data frame.
#   When cat = TRUE  : computes Goodman-Kruskal tau for categorical variables and
#                      displays a GK-tau matrix plot.
#   When cat = FALSE : builds a correlogram for the numerical variables, overlaid
#                      with significance markers (p > 0.01 positions are crossed out).
#
# References:
#   GK tau  – https://cran.r-project.org/web/packages/GoodmanKruskal/vignettes/GoodmanKruskal.html
#   Corrplot– http://www.sthda.com/english/wiki/visualize-correlation-matrix-using-correlogram
# ========================================================================================
multivariateAnalysis <- function(data, cat) {

  # 7.0 Categorical variable associations ================================================
  if (cat == TRUE) {
    # Compute Goodman-Kruskal tau for a subset of categorical columns
    # -> GK tau quantifies how much knowing one variable reduces uncertainty about another.
    subset    <- c(1:3, 14, 16, 32, 33)
    GKmatrix  <- GKtauDataframe(data[, subset])
    plot(GKmatrix)
  }

  # 7.5 Numerical variable correlations ==================================================
  else {
    # Helper: compute a matrix of pairwise Pearson correlation p-values
    cor.mtest <- function(mat, ...) {
      mat   <- as.matrix(mat)
      n     <- ncol(mat)
      p.mat <- matrix(NA, n, n)
      diag(p.mat) <- 0
      for (i in 1:(n - 1)) {
        for (j in (i + 1):n) {
          tmp          <- cor.test(mat[, i], mat[, j], ...)
          p.mat[i, j]  <- p.mat[j, i] <- tmp$p.value
        }
      }
      colnames(p.mat) <- rownames(p.mat) <- colnames(mat)
      p.mat
    }

    # Select the numerical columns of interest
    numericalVariables <- c(
      "DISTANCE",
      "CRS_DEP_TIME_MINS",
      "CRS_ARR_TIME_MINS",
      "ARR_DELAY",
      "ORIGIN_AIRPORT_LAT",
      "ORIGIN_AIRPORT_LONG",
      "DEST_AIRPORT_LAT",
      "DEST_AIRPORT_LONG"
      # "ORIGIN_AIRPORT_SIZE"
      # "DEST_AIRPORT_SIZE"
    )

    cor   <- cor(data[numericalVariables])
    p.mat <- cor.mtest(data[numericalVariables])

    # Build and display the correlogram
    par(mai = c(0.5, 0.5, 0.5, 0.5))
    col <- colorRampPalette(c("#BB4444", "#EE9988", "#FFFFFF", "#77AADD", "#4477AA"))
    corrplot(cor,
             method    = "color",
             col       = col(200),
             type      = "upper",
             order     = "hclust",
             addCoef.col = "black",   # display correlation coefficients
             tl.col    = "black",
             tl.srt    = 45,
             p.mat     = p.mat,
             sig.level = 0.01,        # cross out cells where p > 0.01
             diag      = FALSE)
    # -> Pairs with p-value > 0.05 are considered insignificant and are crossed out.
    # -> Weak correlations among numerical features is generally a favourable sign.
  }
}
