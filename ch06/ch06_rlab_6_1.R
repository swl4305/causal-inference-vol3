# =====================================================================
# 『계량 인과추론』 제6장 R Lab 6.1
# 제목: 선택편의를 세 요소로 나누고, 통제가 편의를 키우는 경우 보기
#
# 실습 단계
#   ① 참값을 아는 가상 자료를 만든다. 훈련 참여자는 비참여자보다 최근 실업 기간(X)이
#      길고, 자료에 없는 의욕(U)도 높다. 참여자의 일부는 비참여자에게 없는 X 값을 갖는다.
#   ② 단순 비교의 선택편의 B를 Heckman 외(1998)의 세 요소 B1(공통 분포범위 밖),
#      B2(분포 차이), B3(관찰된 X를 맞춘 뒤에도 남는 차이)로 나누고,
#      X로 정확히 짝을 지은 매칭에 남는 편의를 확인한다.
#   ③ 관찰된 변수를 통제했는데 오히려 편의가 커지는 경우(편의 증폭;
#      Steiner & Kim, 2016)를 선형 모형으로 확인한다.
#
# 자료: 가상 자료(set.seed로 고정). 기본 R만 쓴다.
# 이 실습은 종이책 분량 때문에 본문에서 덜어내 보조 웹 자료(7.3.3 보충)에 실었다.
# 실행하면 보조 웹 자료의 상자 출력이 그대로 나온다(ch06_rlab_6_1_output.txt와 대조).
# =====================================================================

set.seed(7)                                       # 결과 고정
n1 <- 50000; n0 <- 150000                         # 참여자 5만 명, 비참여자 15만 명

# ---- 1. ① 가상 자료 -------------------------------------------------------
# X: 신청 전 실업 개월 수(0~12). 참여자는 2~12개월, 비참여자는 0~10개월에 분포
x1 <- sample(2:12, n1, replace = TRUE, prob = seq(1, 3, length.out = 11))   # 긴 쪽에 많음
x0 <- sample(0:10, n0, replace = TRUE, prob = seq(3, 1, length.out = 11))   # 짧은 쪽에 많음
u1 <- rnorm(n1, mean = 0.3)                       # 참여자의 의욕(관찰되지 않음)이 평균 0.3 높다
u0 <- rnorm(n0, mean = 0)
y0_fun <- function(x, u) 1000 - 40 * x + 50 * u + rnorm(length(x), sd = 100)  # 훈련이 없을 때의 월소득
tau <- 100                                        # 참값: 참여자의 평균 효과(ATT)
y1 <- y0_fun(x1, u1) + tau                        # 참여자의 관찰 소득
y1_cf <- y1 - tau                                 # 참여자의 반사실 Y(0)(가상 자료라 알 수 있다)
y0 <- y0_fun(x0, u0)                              # 비참여자의 관찰 소득

# ---- 2. ② 세 요소 분해 ----------------------------------------------------
S  <- intersect(unique(x1), unique(x0))           # 공통 분포범위: 2~10개월
f1 <- prop.table(table(factor(x1, levels = 0:12)))  # 참여자의 X 분포
f0 <- prop.table(table(factor(x0, levels = 0:12)))  # 비참여자의 X 분포
m1 <- tapply(y1_cf, factor(x1, levels = 0:12), mean)  # 참여자의 X별 Y(0) 평균
m0 <- tapply(y0,    factor(x0, levels = 0:12), mean)  # 비참여자의 X별 Y(0) 평균
inS <- as.character(0:12) %in% as.character(S)
B  <- mean(y1_cf) - mean(y0)
B1 <- sum((f1 * m1)[!inS], na.rm = TRUE) - sum((f0 * m0)[!inS], na.rm = TRUE)
B2 <- sum((m0 * (f1 - f0))[inS])
B3 <- sum((f1 * (m1 - m0))[inS])
PX <- sum(f1[inS])                                # 참여자 가운데 공통 분포범위 안에 있는 비율
res <- data.frame(
  항목 = c("단순 비교의 선택편의 B", "B1 공통 분포범위 밖", "B2 분포 차이",
           "B3 X를 맞춘 뒤 남는 차이", "B1+B2+B3"),
  값 = round(c(B, B1, B2, B3, B1 + B2 + B3), 1))
print(res, row.names = FALSE)
cat("참여자 중 공통 분포범위 안의 비율 PX =", round(PX, 3), "\n\n")

# 추정치 비교: 단순 비교 vs X로 정확히 짝지은 매칭(공통 분포범위 안의 ATT)
naive <- mean(y1) - mean(y0)
w <- f1[inS] / sum(f1[inS])                       # 공통 분포범위 안 참여자의 X 분포
match_est <- sum(w * (tapply(y1, factor(x1, levels = 0:12), mean)[inS] - m0[inS]))
cat("참값 ATT =", tau, "\n")
cat("단순 비교 =", round(naive, 1), " (편의", round(naive - tau, 1), ")\n")
cat("X 정확 매칭(공통 분포범위 안) =", round(match_est, 1),
    " (편의", round(match_est - tau, 1), "= B3/PX", round(B3 / PX, 1), ")\n\n")

# ---- 3. ③ 통제가 편의를 키우는 경우(편의 증폭) --------------------------------
# 처치 강도 D는 관찰되는 Z와 관찰되지 않는 U에 따라 정해지고,
# 결과 Y는 D와 U에만 영향을 받는다(Z는 Y에 직접 영향을 주지 않는다).
n <- 200000
Z <- rnorm(n); U <- rnorm(n)
D <- 0.8 * Z + 0.3 * U + rnorm(n, sd = sqrt(1 - 0.8^2 - 0.3^2))  # 표준화한 처치(분산 1)
Y <- 0.5 * D + 0.5 * U + rnorm(n)                                  # 참값 효과 0.5
b_naive <- coef(lm(Y ~ D))["D"]
b_adjZ  <- coef(lm(Y ~ D + Z))["D"]
cat("참값 효과 = 0.5\n")
cat("Z를 통제하지 않은 회귀 =", round(b_naive, 3), " (편의", round(b_naive - 0.5, 3), ")\n")
cat("Z를 통제한 회귀       =", round(b_adjZ, 3), " (편의", round(b_adjZ - 0.5, 3), ")\n")
cat("공식으로 본 편의: 통제 전 0.3×0.5 = 0.15, 통제 후 0.15/(1−0.8²) =",
    round(0.15 / (1 - 0.8^2), 3), "\n")

cat("\nR ", R.version$major, ".", R.version$minor, "\n", sep = "")
