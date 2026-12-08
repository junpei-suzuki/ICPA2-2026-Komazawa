N <- 20
k <- 2
df <- N - k

beta <- 2.1
se   <- 1.35
tval <- beta / se

2 * (1 - pt(abs(tval), df))
