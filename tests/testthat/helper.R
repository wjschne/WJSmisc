# A correlation matrix used in several files
R3 <- tri2cor(c(.5, .4, .3), c("y", "x1", "x2"))

# Forget which old names have warned, so each test sees the first warning
reset_renamed <- function() {
  rm(list = ls(renamed_warned), envir = renamed_warned)
}
