setwd("C:\\R\\")

library("readxl")
library(lavaan) # 安装并载入lavaan包
library(haven)
library(semTools)
library(lavaan)
library(boot)

data<-read_excel("C_factor.xlsx")

HS.model <- ' 
Factor  =~ P1 + P2 + P3+ P4 + P5 + P6
       '

fit <- cfa(HS.model, data=data, std.lv=T,estimator="ML")

summary(fit, fit.measures=TRUE, standardized = TRUE)
fitMeasures(fit, c("rmsea","rmsea.ci.lower","rmsea.ci.upper",
                   "srmr","cfi","tli","aic","bic"))

#看残差项
chisq  <- fitMeasures(fit, "chisq")
df     <- fitMeasures(fit, "df")
n      <- nrow(data)          # 你的样本量
c(chi2df = chisq/df, n = n)
summary(fit, fit.measures=TRUE)

# 计算 HTMT
htmt_results <- htmt(model = HS.model, data = data)
# 查看结果
print(htmt_results, digits = 3)

# 提取标准化载荷 lambda
lambda <- lavInspect(fit, "std")$lambda   # 9×3 矩阵

# 计算 AVE（按列算）
AVE <- colSums(lambda^2) / (colSums(lambda^2) + colSums(1 - lambda^2))
names(AVE) <- c("visual", "textual", "speed")
AVE
fitMeasures(fit, "rmsea.pvalue")


library(semTools)
library(lavaan)
library(boot)

# ==========  CFA model ==========
fit <- cfa(HS.model, data = data, std.lv = TRUE, estimator = "MLR")

# ========== 2. 计算 HTMT 点估计 ==========
htmt_results <- htmt(model = HS.model, data = data)
print(htmt_results, digits = 3)

# ========== 3. 更稳健的 Bootstrap 函数 ==========

htmt_for_boot <- function(data, indices) {
  d <- data[indices, ]
  
  # 检查数据是否有足够变异
  if (nrow(d) < 30 || any(apply(d, 2, var, na.rm = TRUE) == 0)) {
    return(rep(NA, 6))
  }
  
  result <- tryCatch({
    htmt(model = HS.model, data = d)$htmt
  }, error = function(e) {
    return(NULL)
  }, warning = function(w) {
    return(NULL)
  })
  
  if (is.null(result) || any(is.na(result))) return(rep(NA, 6))
  
  # 提取上三角
  htmt_vec <- result[upper.tri(result)]
  
  # 确保返回数值
  if (any(is.na(htmt_vec)) || any(is.infinite(htmt_vec))) {
    return(rep(NA, 6))
  }
  
  return(as.numeric(htmt_vec))
}

# ========== 4. 运行 Bootstrap（减少次数先测试） ==========
set.seed(123)

# 先尝试 500 次，看是否稳定
boot_results <- boot(data = data, statistic = htmt_for_boot, R = 500)

# 检查收敛情况
converged <- apply(boot_results$t, 1, function(x) !any(is.na(x)))
cat("收敛的 Bootstrap 样本:", sum(converged), "/", length(converged), "\n")

# ========== 5. 手动计算百分位 CI（避免 boot.ci 报错） ==========

factor_names <- c("EE1", "EE2", "EE3", "EE4")
pair_names <- c("EE1↔EE2", "EE1↔EE3", "EE1↔EE4", 
                "EE2↔EE3", "EE2↔EE4", "EE3↔EE4")

ci_results <- data.frame(
  因子对 = pair_names,
  HTMT点估计 = round(as.numeric(boot_results$t0), 3),
  CI下限 = NA,
  CI上限 = NA,
  判断 = NA
)

for (k in 1:6) {
  # 提取第 k 个 HTMT 的 Bootstrap 分布（排除 NA）
  boot_dist <- boot_results$t[, k]
  boot_dist <- boot_dist[!is.na(boot_dist)]
  
  if (length(boot_dist) > 10) {  # 至少10个有效样本
    # 手动计算百分位 CI
    ci_lower <- quantile(boot_dist, probs = 0.025, na.rm = TRUE)
    ci_upper <- quantile(boot_dist, probs = 0.975, na.rm = TRUE)
    
    ci_results$CI下限[k] <- round(as.numeric(ci_lower), 3)
    ci_results$CI上限[k] <- round(as.numeric(ci_upper), 3)
    
    # 判断
    if (ci_results$CI上限[k] < 0.85) {
      ci_results$判断[k] <- "✅ 稳健通过"
    } else if (ci_results$CI下限[k] > 0.85) {
      ci_results$判断[k] <- "❌ 稳健不通过"
    } else {
      ci_results$判断[k] <- "⚠️ 区间跨越阈值"
    }
  } else {
    ci_results$判断[k] <- "❌ 样本不足"
  }
}

# ========== 6. 输出结果 ==========
cat("\n=== 4 因子模型 HTMT Bootstrap 95% CI ===\n")
print(ci_results, row.names = FALSE)

# 查看 EE1 的结果
ee1_rows <- grep("^EE1", ci_results$因子对)
cat("\n=== EE1 区分效度 ===\n")
print(ci_results[ee1_rows, ], row.names = FALSE)

# 或者查看完整的矩阵
htmt_results$htmt