dta <- readRDS("/cloud/project/07_USPresident.RDS")

pnorm(55, mean = 50, sd = 10)

1 - pnorm(70, mean = 50, sd = 10)

pnorm(60, mean = 50, sd = 10) - pnorm(30, mean = 50, sd = 10)

qnorm(0.15, mean = 50, sd = 10)

qnorm(1 - 0.05, mean = 50, sd = 10)

# 現職立候補
OLSResult_Incum <- lm(Vote100 ~ RDI, data = dta, subset = (Reelection == 1))
summary(OLSResult_Incum)

2 * (1 - pt(abs(3.928), df = 7))

confint(OLSResult_Incum)

# 現職不出馬
OLSResult_NoIncum <- lm(Vote100 ~ RDI, data = dta, subset = (Reelection == 0))
summary(OLSResult_NoIncum)

2 * (1 - pt(abs(0.953), df = 7))

confint(OLSResult_NoIncum)

true <- 0.6986 # 真の値
se   <- 0.7330 # 標準誤差
cval <- qnorm(0.95, mean = 0, sd = se) # 片側5%水準の臨界値

1 - pnorm(cval, mean = true, sd = se) # 検出力
