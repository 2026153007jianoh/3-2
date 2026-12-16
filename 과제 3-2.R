# 통계학입문 과제 2 — 단측 Z-가설검정
# 이름: 오지안  학번: 2026153007
# base R만 사용

# [상황] 음료의 공칭 평균 용량은 500mL임.
# 표본 크기 36, 표본평균 496mL, 모표준편차 12mL
# 실제 평균이 500mL보다 작은지 유의수준 5%에서 검정

# 문제 1. 가설
# H0: mu = 500mL
# H1: mu < 500mL

mu_0 <- 500
x_bar <- 496
sigma <- 12
n <- 36
alpha <- 0.05

# 문제 2. 표준오차
standard_error <- sigma / sqrt(n)

# 문제 3. Z-검정통계량
z_stat <- (x_bar - mu_0) / standard_error

# 문제 4. 왼쪽 단측검정의 임계값
critical_z <- qnorm(alpha)

# 문제 5. p-value
p_value <- pnorm(z_stat)

cat("2. 표준오차:", standard_error, "\n")
cat("3. Z-검정통계량:", z_stat, "\n")
cat("4. 임계값:", critical_z, "\n")
cat("5. p-value:", p_value, "\n")

# 문제 6. if/else를 사용한 귀무가설 기각 여부 판단
if (p_value < alpha) {
  cat("귀무가설을 기각함\n")
} else {
  cat("귀무가설을 기각하지 못함\n")
}

# 문제 7. 표준정규분포 그래프와 왼쪽 기각역
x <- seq(-4, 4, length.out = 500)
y <- dnorm(x)

plot(x, y, type = "n",
     main = "Left-tailed Z test (alpha = 0.05)",
     xlab = "Z", ylab = "Density")

# 임계값 왼쪽의 기각역을 음영으로 표시
reject_x <- x[x <= critical_z]
reject_y <- dnorm(reject_x)
polygon(c(reject_x[1], reject_x, tail(reject_x, 1)),
        c(0, reject_y, 0),
        col = "gray80", border = NA)

# 전체 표준정규분포 곡선을 다시 표시
lines(x, y, lwd = 2)

# 임계값과 검정통계량을 수직선으로 표시
abline(v = critical_z, lty = 2, lwd = 2)
abline(v = z_stat, lty = 3, lwd = 2)

legend("topleft",
       legend = c("Standard normal density",
                  "Critical value",
                  "Test statistic",
                  "Rejection region"),
       lty = c(1, 2, 3, NA),
       lwd = c(2, 2, 2, NA),
       pch = c(NA, NA, NA, 15),
       pt.cex = 1.2,
       col = c("black", "black", "black", "gray80"),
       bty = "n")

# [서술] 검정 결과 해석
# p-value는 약 0.02275로 유의수준 0.05보다 작다.
# 따라서 귀무가설을 기각하며, 실제 평균 용량이 500mL보다 작다고 볼 통계적 근거가 있다.
