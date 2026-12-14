library(sentineldetect)

ptb <- read.csv(file.choose())
ptb_age = ptb$age

detect_missing(ptb_age)
