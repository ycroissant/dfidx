library(dfidx)

y <- c("1.1", "1.10", "2")
data <- data.frame(task = rep(y, each = 2L), alt = rep(1:2, 3L))
data$task_factor <- factor(data$task)
character_idx <- idx(dfidx(data, idx = c("task", "alt")))
factor_idx <- idx(dfidx(data, idx = c("task_factor", "alt")))
stopifnot(identical(factor_idx$task_factor, character_idx$task))
stopifnot(identical(factor_idx$alt, character_idx$alt))

data$task_factor <- factor(rep(c("1", "1.000000001", "2"), each = 2L))
result <- idx(dfidx(data, idx = c("task_factor", "alt")))
stopifnot(identical(result$task_factor, rep(c(1, 1.000000001, 2), each = 2L)))

data$task_factor <- factor(rep(c("1", "2", "3"), each = 2L))
result <- idx(dfidx(data, idx = c("task_factor", "alt")))
stopifnot(identical(result$task_factor, rep(1:3, each = 2L)))
