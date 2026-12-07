#' Weighted mean of individual welfare observations
#'
#' @param welfare Unclassed numeric vector of finite welfare values.
#' @param weight Unclassed numeric vector of finite, nonnegative weights, one
#'   for each welfare value. The total weight must be finite and positive.
#' @return A list with one element, `mean`, containing the weighted mean.
#'   Invalid inputs or a non-finite result raise an error.
#' @export
#' @examples
#' pipmd_mean(c(2, 8), c(1, 2))
pipmd_mean <- function(welfare, weight) {
  if (is.object(welfare) || !is.numeric(welfare) || !is.null(dim(welfare)) ||
      !all(is.finite(welfare))) {
    cli::cli_abort("{.arg welfare} must be a finite, unclassed numeric vector.")
  }
  if (is.object(weight) || !is.numeric(weight) || !is.null(dim(weight)) ||
      !all(is.finite(weight))) {
    cli::cli_abort("{.arg weight} must be a finite, unclassed numeric vector.")
  }
  if (length(welfare) != length(weight)) {
    cli::cli_abort("{.arg welfare} and {.arg weight} must have the same length.")
  }
  total_weight <- sum(weight)
  if (any(weight < 0) || !is.finite(total_weight) || total_weight <= 0) {
    cli::cli_abort(
      "{.arg weight} must be nonnegative with a positive total that is finite."
    )
  }

  result <- as.numeric(collapse::fmean(welfare, w = weight, na.rm = FALSE))
  if (!is.finite(result)) {
    # Scale by powers of two so opposing products can cancel before division.
    max_exponent <- .Machine$double.max.exp - 1L
    sum_bound <- ceiling(log2(max(abs(welfare)))) + ceiling(log2(total_weight))
    shift <- max(1, sum_bound - max_exponent)
    welfare_shift <- min(shift, max_exponent)
    welfare_scale <- 2^welfare_shift
    weight_scale <- 2^(shift - welfare_shift)
    scaled_products <- (welfare / welfare_scale) * (weight / weight_scale)
    scaled_sum <- collapse::fsum(scaled_products, na.rm = FALSE)
    result <- (scaled_sum / (total_weight / weight_scale)) * welfare_scale
  }
  if (!is.finite(result)) {
    cli::cli_abort("The weighted mean is not finite.")
  }
  return(list(mean = result))
}
