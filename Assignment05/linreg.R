# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  stopifnot(is.numeric(regressionSource), length(regressionLength)==1L,
            is.finite(regressionLength), regressionLength>=2, regressionLength==floor(regressionLength),
            length(regressionOffset)==1L, is.finite(regressionOffset), regressionOffset>=0,
            regressionOffset==floor(regressionOffset))
  n <- length(regressionSource)
  if (regressionLength>n) stop("regressionLength cannot be greater than the number of elements in regressionSource")
  if (regressionOffset>=regressionLength) stop("regressionOffset must be less than regressionLength")
  # Index limits follow the supplied pseudocode literally.
  start_index <- max(1,n-regressionLength+regressionOffset)
  end_index <- min(n,n-regressionOffset)
  if (end_index-start_index<1L) stop("Regression subset must contain at least two observations")
  source_subset <- regressionSource[start_index:end_index]
  index_values <- seq_along(source_subset)
  mean_index <- sum(index_values)/length(index_values)
  mean_source <- sum(source_subset)/length(source_subset)
  numerator <- sum((index_values-mean_index)*(source_subset-mean_source))
  denominator <- sum((index_values-mean_index)^2)
  slope <- numerator/denominator
  intercept <- mean_source-slope*mean_index
  predicted_values <- slope*index_values+intercept
  result <- list(slope=slope, intercept=intercept, predicted_values=predicted_values)
  return(result)
}
