# Training-model calculations shared with the CAT reporting script.
aes_information_ratio <- function(text_info, average_closed_info, theta) {
  in_range <- theta >= -2 & theta <= 2
  mean((text_info / (average_closed_info + 1e-9))[in_range], na.rm = TRUE)
}

aes_training_equivalence <- function(baseline, all_texts, top5, closed_items) {
  theta <- seq(-4, 4, 0.1)
  average_closed_info <- mirt::testinfo(baseline, Theta = theta) / length(closed_items)
  fits <- list("All Texts" = all_texts, "Top 5 Texts" = top5)
  values <- vapply(fits, function(fit) {
    items <- colnames(fit@Data$data)
    indices <- match(setdiff(items, closed_items), items)
    info <- mirt::testinfo(fit, Theta = theta, which.items = indices)
    if (!is.null(dim(info))) info <- rowSums(info)
    aes_information_ratio(info, average_closed_info, theta)
  }, numeric(1))
  data.frame(Model = names(values), AvgEquivalence = unname(values))
}
