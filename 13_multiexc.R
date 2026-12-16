# ==============================================================================
# 第13回 多変量回帰分析：実習編（13_multiexc.R）
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. 実習の準備：データのインポートと確認
# ------------------------------------------------------------------------------
rm(list = ls())

sales <- readRDS("sales.RDS")
baseball <- readRDS("baseball.RDS")

head(sales)
head(baseball)


# ------------------------------------------------------------------------------
# 1. 多変量回帰の実装と解釈
# ------------------------------------------------------------------------------
# 二変量モデル（気温のみ）
sales_bivar <- lm(RetailBillions ~ temperature, data = sales)
summary(sales_bivar)

# 多変量モデル（気温 ＋ 12月ダミー）
sales_multi <- lm(RetailBillions ~ temperature + month12, data = sales)
summary(sales_multi)

# 信頼区間の計算
confint(sales_multi)               # デフォルトは95%信頼区間
confint(sales_multi, level = 0.99) # levelオプションで水準を変更可能


# ------------------------------------------------------------------------------
# 2. 多重共線性と変数の標準化
# ------------------------------------------------------------------------------
# --- 2-1. 多重共線性（Multicollinearity） ---

# パターン1：摂氏温度（(華氏 - 32) / 1.8）を作成して投入（完全多重共線性）
sales$temp_c <- (sales$temperature - 32) / 1.8
sales_col1 <- lm(RetailBillions ~ temperature + temp_c + month12, data = sales)
summary(sales_col1)

# 散布図で完全な相関を確認
plot(sales$temperature, sales$temp_c)

# パターン2：華氏温度にわずかな誤差を加えた変数を作成して投入
set.seed(123)
sales$temp_noise <- sales$temperature + rnorm(nrow(sales), mean = 0, sd = 0.5)
sales_col2 <- lm(RetailBillions ~ temperature + temp_noise + month12, data = sales)
summary(sales_col2)

# 散布図でほぼ完全な相関を確認
plot(sales$temperature, sales$temp_noise)


# --- 2-2. 変数の標準化と標準化係数 ---

# 標準化なしのモデル
baseball_res <- lm(salary ~ BatAvg + hr, data = baseball)
summary(baseball_res)

# 方法1：あらかじめ標準化した新しい変数を作成してから分析する
baseball$salary_std <- scale(baseball$salary)
baseball$BatAvg_std <- scale(baseball$BatAvg)
baseball$hr_std <- scale(baseball$hr)

baseball_std1 <- lm(salary_std ~ BatAvg_std + hr_std, data = baseball)
summary(baseball_std1)

# 方法2：lm() 関数の式の中で直接 scale() を使って標準化する
baseball_std2 <- lm(scale(salary) ~ scale(BatAvg) + scale(hr), data = baseball)
summary(baseball_std2)


# ------------------------------------------------------------------------------
# 3. F検定
# ------------------------------------------------------------------------------
# パターン1：すべての係数が0かどうか（lm() の出力最下行 F-statistic で確認）
summary(baseball_res)

# パターン2：手動でF検定を実装する（H0: beta_1 = beta_2 の検証）
# 非制約モデル（すでに推定した baseball_std2）から決定係数と自由度を取り出す
r2_unres <- summary(baseball_std2)$r.squared
df_unres <- summary(baseball_std2)$df[2] # 残差の自由度 (N - k)

# 制約モデル：H0: beta_1 = beta_2 のもとでは scale(BatAvg) + scale(hr) の和を1つの変数として投入する
baseball_const <- lm(scale(salary) ~ I(scale(BatAvg) + scale(hr)), data = baseball)
r2_res <- summary(baseball_const)$r.squared

# 制約の数 q = 1（等号が1つ）
q <- 1

# F値の計算
f_val <- ((r2_unres - r2_res) / q) / ((1 - r2_unres) / df_unres)
f_val

# 有意水準5%（上側5%）の臨界値
qf(0.95, df1 = q, df2 = df_unres)

# 計算されたF値に対応するp値（右側面積なので 1 - pf()）
1 - pf(f_val, df1 = q, df2 = df_unres)
