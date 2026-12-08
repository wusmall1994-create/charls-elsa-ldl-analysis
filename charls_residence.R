source("load_charls.R")
eligible <- subset(h, r1agey >= 50 & r1dyslipe == 0 & x >= cut)
eligible$complete <- with(eligible, is.finite(y) & y > 0 & r3dyslipe %in% 0:1)
print(attr(eligible$h1rural, "label"))
print(attr(eligible$h1rural, "labels"))
print(table(eligible$h1rural, useNA = "always"))
groups <- lapply(0:1, function(code) {
  group <- eligible[which(eligible$h1rural == code), ]
  observed <- subset(group, complete)
  elevated <- observed$y >= cut
  events <- sum(elevated & observed$r3dyslipe == 0)
  interval <- prop.test(events, nrow(observed), correct = FALSE)$conf.int
  c(eligible = nrow(group), complete = nrow(observed), elevated = sum(elevated),
    events = events, proportion = events / nrow(observed), lower = interval[1], upper = interval[2])
})
counts <- do.call(rbind, groups)
rownames(counts) <- c("Urban", "Rural")
print(counts)
urban <- counts["Urban", ]
rural <- counts["Rural", ]
difference <- rural["proportion"] - urban["proportion"]
# Newcombe interval for two independent proportions using Wilson score limits.
print(100 * c(difference = difference,
  lower = difference - sqrt((rural["proportion"] - rural["lower"])^2 + (urban["upper"] - urban["proportion"])^2),
  upper = difference + sqrt((rural["upper"] - rural["proportion"])^2 + (urban["proportion"] - urban["lower"])^2)))
