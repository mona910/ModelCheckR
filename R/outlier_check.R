#' Outlier and Influence Check Using Cook's Distance
#'
#' Identifies influential observations in a linear
#' regression model using Cook's Distance.
#'
#' @param model A fitted linear model object.
#' @param influential_only Logical. If \code{TRUE}, only returns observations
#'   flagged as "Influential". Default is \code{FALSE}.
#'
#' @return A data frame containing observation number,
#' Cook's Distance, and influence flag.
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' outlier_check(fit)
#' outlier_check(fit, influential_only = TRUE)
#'
#' @export

outlier_check <- function(model, influential_only = FALSE){

  # Input validation
  if (!inherits(model, "lm")) {
    stop("model must be an object of class 'lm'")
  }

  if (!is.logical(influential_only) || length(influential_only) != 1) {
    stop("influential_only must be a single logical value (TRUE or FALSE)")
  }

  cook <- cooks.distance(model)

  n <- length(cook)

  threshold <- 4 / n

  flag <- ifelse(
    cook > threshold,
    "Influential",
    "Not Influential"
  )

  result <- data.frame(
    Observation = seq_along(cook),
    Cooks_Distance = round(as.numeric(cook), 4),
    Flag = flag,
    row.names = NULL
  )

  # Logika penyaringan jika influential_only = TRUE
  if (influential_only) {
    result <- result[result$Flag == "Influential", ]
    # Reset penomoran baris data frame agar rapi kembali dari angka 1
    rownames(result) <- NULL
  }

  return(result)

}
