# ==============================================================
# 제3권 제2장 R Lab 2.1  잠재적 결과의 세계
#   ① 과학 표 만들기  ② ATE·ATT·ATU  ③ 단순 비교의 분해
#   ④ 무작위 배정 1,000회 반복
# 이 실습의 자료는 모두 가상으로 만든 것이며 실제 자료가 아니다.
# 바탕: 저자의 강의자료(계량분석 4-1 제2주 R 실습 1)
# 본문에는 코드를 싣지 않았다. 이 파일을 RStudio에서 열어 처음부터 끝까지 실행하면
# 본문 상자에 실린 출력이 그대로 나온다(같은 폴더의 *_output.txt와 대조).
# ==============================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------
# 처음 한 번만 설치하면 된다. 이미 설치했다면 이 두 줄은 건너뛰어도 된다.
if (!requireNamespace("randomizr", quietly = TRUE)) install.packages("randomizr", repos = "https://cloud.r-project.org")
if (!requireNamespace("estimatr", quietly = TRUE)) install.packages("estimatr", repos = "https://cloud.r-project.org")
library(randomizr)   # 무작위 배정을 정확하게 수행하는 패키지
library(estimatr)    # 설계에 맞는 표준오차로 차이를 추정하는 패키지

set.seed(2026)       # 누가 실행해도 같은 결과가 나오도록 난수의 시작점을 고정

# ---- ① 과학 표: 모든 사람의 두 잠재적 결과를 만든다 ----------------
N   <- 10000                         # 가상 모집단의 크기: 1만 명
x   <- rnorm(N, mean = 0, sd = 1)    # 건강에 대한 관심(연구자는 관찰하지 못한다고 가정)
Y0  <- 50 + 10 * x + rnorm(N, 0, 5)  # Y_i(0): 민간보험이 없을 때의 건강점수
tau <- 5 + 2 * x                     # 개인 효과: 관심이 높은 사람일수록 효과도 크다(이질적 효과)
Y1  <- Y0 + tau                      # Y_i(1): 민간보험이 있을 때의 건강점수

science <- data.frame(id = 1:N, Y1 = Y1, Y0 = Y0, tau = tau)  # 과학 표(현실에서는 볼 수 없음)
print(head(round(science, 2), 5))    # 앞의 다섯 줄만 보기

ATE <- mean(tau)                     # 평균처치효과: 모든 사람의 효과 평균
cat("참 ATE =", round(ATE, 3), "\n")

# ---- ② 자기선택: 건강에 관심이 많은 사람이 보험에 더 많이 든다 ------
D_self <- as.numeric(x + rnorm(N, 0, 1) > 0)   # 1 = 가입, 0 = 미가입
p      <- mean(D_self)                         # 가입한 사람의 비율
ATT    <- mean(tau[D_self == 1])               # 가입한 사람들의 효과 평균
ATU    <- mean(tau[D_self == 0])               # 가입하지 않은 사람들의 효과 평균
cat("가입 비율 p =", round(p, 3), "\n")
cat("ATT =", round(ATT, 3), " ATU =", round(ATU, 3), "\n")
cat("확인: p*ATT + (1-p)*ATU =", round(p * ATT + (1 - p) * ATU, 3), "\n")  # 식 (2.5)

# ---- ③ 단순 비교의 분해 ------------------------------------------
Y_obs <- ifelse(D_self == 1, Y1, Y0)           # 관찰되는 결과: 둘 중 하나만 보인다(식 2.1)
naive <- mean(Y_obs[D_self == 1]) - mean(Y_obs[D_self == 0])   # 단순 비교
bias0 <- mean(Y0[D_self == 1]) - mean(Y0[D_self == 0])         # 선택편의(기저 차이)
heter <- (1 - p) * (ATT - ATU)                                 # 효과 이질성 항

cat("단순 비교            =", round(naive, 3), "\n")
cat(" = ATT + 선택편의    =", round(ATT, 3), "+", round(bias0, 3), "\n")    # 식 (2.6)
cat(" = ATE + 선택편의 + 이질성 항 =", round(ATE, 3), "+", round(bias0, 3),
    "+", round(heter, 3), "\n")                                         # 식 (2.7)

# 비교를 위해 효과가 모든 사람에게 같은(5점) 경우도 계산한다
Y1c    <- Y0 + 5
naive_c <- mean(Y1c[D_self == 1]) - mean(Y0[D_self == 0])
cat("효과가 같을 때의 단순 비교 =", round(naive_c, 3), "(= 5 +", round(bias0, 3), ")\n")

# ---- ④ 무작위 배정을 1,000번 되풀이한다 -----------------------------
R <- 1000
naive_rand <- numeric(R)
for (r in 1:R) {
  D_r <- complete_ra(N = N, m = N / 2)           # 정확히 절반을 무작위로 처치에 배정
  naive_rand[r] <- mean(Y1[D_r == 1]) - mean(Y0[D_r == 0])
}
cat("무작위배정 1,000회: 단순 비교의 평균 =", round(mean(naive_rand), 3),
    " 표준편차 =", round(sd(naive_rand), 3), "\n")
cat("  최솟값 =", round(min(naive_rand), 3), " 최댓값 =", round(max(naive_rand), 3), "\n")

# 한 번의 무작위 배정에서 표준오차와 신뢰구간까지 구해 보기
D_one <- complete_ra(N = N, m = N / 2)
dat   <- data.frame(Y = ifelse(D_one == 1, Y1, Y0), D = D_one)
print(difference_in_means(Y ~ D, data = dat))

# 무작위 배정 분포를 그림으로 보기(그림 2-4)
hist(naive_rand, breaks = 30, main = "무작위배정 1,000회의 단순 비교",
     xlab = "단순 비교(처치 평균 - 통제 평균)", col = "grey85", border = "white")
abline(v = ATE, lwd = 2)            # 세로선: 참 ATE

# 그림을 위해 결과를 파일로 저장(선택)
write.csv(data.frame(naive_rand = naive_rand), "ch02_rlab_2_1_rand.csv", row.names = FALSE)
write.csv(data.frame(item = c("ATE", "ATT", "ATU", "p", "naive", "bias0", "heter", "naive_const"),
                     value = c(ATE, ATT, ATU, p, naive, bias0, heter, naive_c)),
          "ch02_rlab_2_1_summary.csv", row.names = FALSE)
