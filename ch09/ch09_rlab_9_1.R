# =====================================================================
# 『계량 인과추론』 제9장 R Lab 9.1
# 제목: 처치를 받지 않은 사람이 있을 때 무엇을 비교해야 하는가
#
# 실습 단계
#   ① 순응 유형(순응자·항상 참여자·항상 불참자)이 섞인 가상 실험 자료를 만든다
#      (관찰되지 않는 '의욕'이 순응 유형과 결과에 함께 영향을 준다).
#   ② 배정대로의 비교(처치의향 효과), 1단계(수령률 차이), Wald 추정치,
#      2단계 최소제곱(2SLS)과 강건 표준오차를 계산한다.
#   ③ 흔한 잘못된 비교(실제 수령자와 미수령자 비교, 미수령자를 뺀 비교)와
#      한쪽 불순응 공식(Bloom 보정)을 양쪽 불순응 자료에 쓴 결과를 참값과 견준다.
#
# 자료: 가상 자료(set.seed로 고정). 참값(순응자의 평균효과)을 알고 있으므로
#       각 방법이 참값에 가까운지 직접 확인할 수 있다.
# 기호: 이 책의 기호를 따른다. 무작위 배정(도구) = Z, 실제로 받은 처치 = D. 원 문헌과 같은 표기다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch09_rlab_9_1_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비: 없으면 설치하고 불러온다 ----------------------------
for (p in c("AER", "sandwich", "lmtest")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")   # 처음 한 번만 설치
}
library(AER)       # ivreg(): 2단계 최소제곱(도구변수 회귀)
library(sandwich)  # vcovHC(): 이분산 강건 표준오차
library(lmtest)    # coeftest(), bptest(): 계수 검정, Breusch-Pagan 검정

set.seed(2026)     # 난수를 고정해 누가 실행해도 같은 결과가 나오게 한다
n <- 10000         # 실험 참여자 수

# ---- ① 가상 자료 만들기 ---------------------------------------------------
U <- rnorm(n)                                  # 관찰되지 않는 의욕(연구자는 모른다)
# 순응 유형: 의욕이 높을수록 「항상 참여자」, 낮을수록 「항상 불참자」가 되기 쉽다
p_at <- plogis(-2.0 + 1.2 * U)                 # 항상 참여자가 될 확률
p_nt <- plogis(-0.3 - 1.2 * U)                 # 항상 불참자가 될 확률
r    <- runif(n)
type <- ifelse(r < p_at, "항상참여",
        ifelse(r < p_at + p_nt, "항상불참", "순응"))   # 반항자(defier)는 없다고 가정(단조성)

Z <- rbinom(n, 1, 0.5)                         # 무작위 배정: 1 = 처치집단, 0 = 통제집단
# 실제로 받은 처치 D: 순응자는 배정대로, 항상 참여자는 늘 1, 항상 불참자는 늘 0
D <- ifelse(type == "항상참여", 1, ifelse(type == "항상불참", 0, Z))

# 잠재적 결과(소득, 만 원): 의욕이 높을수록 처치와 무관하게 소득이 높다
Y0  <- 200 + 30 * U + rnorm(n, 0, 20)
eff <- ifelse(type == "순응", 20, ifelse(type == "항상참여", 35, 10))  # 유형마다 효과가 다르다
Y1  <- Y0 + eff
Y   <- ifelse(D == 1, Y1, Y0)                   # 관찰되는 결과: 실제로 받은 처치에 따라 정해진다
# 배제 제약: 배정 Z는 실제 처치 D를 거치지 않고는 Y에 영향을 주지 않는다(위 식에 Z가 없다)

true_cace <- mean(eff[type == "순응"])         # 참값: 순응자의 평균효과(= 20)

# ---- ② 배정대로의 비교와 도구변수 추정 -----------------------------------
itt_y <- mean(Y[Z == 1]) - mean(Y[Z == 0])     # 처치의향 효과(배정이 결과에 미친 효과)
fs    <- mean(D[Z == 1]) - mean(D[Z == 0])     # 1단계: 두 집단의 처치 수령률 차이
wald  <- itt_y / fs                             # Wald 추정치 = ITT / 1단계

m_itt <- lm(Y ~ Z)                              # 처치의향 효과를 회귀로
se_itt <- sqrt(vcovHC(m_itt, type = "HC2")[2, 2])            # HC2 강건 표준오차
m_iv  <- ivreg(Y ~ D | Z)                       # 2SLS: D를 Z로 '도구'함
se_iv <- sqrt(vcovHC(m_iv, type = "HC0")[2, 2])              # 강건 표준오차(HC0)
bp    <- bptest(m_itt)                          # 기본 가정 점검: 이분산(Breusch-Pagan)

# ---- ③ 흔한 잘못된 비교 -----------------------------------------------------
as_treated  <- mean(Y[D == 1]) - mean(Y[D == 0])                       # 실제 수령자 대 미수령자
per_protocol <- mean(Y[Z == 1 & D == 1]) - mean(Y[Z == 0 & D == 0])   # 배정대로 받은 사람끼리
bloom_wrong <- itt_y / mean(D[Z == 1])          # 한쪽 불순응 공식: ITT / 처치집단 수령률

# ---- 결과 출력 -------------------------------------------------------------
cat("순응 유형 비율(%):", paste(names(table(type)), round(100 * prop.table(table(type)), 1), collapse = ", "), "\n")
cat(sprintf("처치집단 수령률 %.3f, 통제집단 수령률 %.3f\n", mean(D[Z == 1]), mean(D[Z == 0])))
res <- data.frame(
  항목 = c("참값: 순응자의 평균효과(CACE)",
           "처치의향 효과(ITT)",
           "1단계(수령률 차이)",
           "Wald 추정치 = ITT / 1단계",
           "2SLS 추정치",
           "실제 수령자와 미수령자 비교(as-treated)",
           "배정대로 받은 사람끼리 비교(per-protocol)",
           "Bloom 공식을 잘못 쓴 값(ITT/처치집단 수령률)"),
  값 = round(c(true_cace, itt_y, fs, wald, coef(m_iv)[2], as_treated, per_protocol, bloom_wrong), 3)
)
print(res, row.names = FALSE)
cat(sprintf("강건 표준오차: ITT %.3f, 2SLS %.3f (2SLS 95%% 신뢰구간 %.2f ~ %.2f)\n",
            se_itt, se_iv, coef(m_iv)[2] - 1.96 * se_iv, coef(m_iv)[2] + 1.96 * se_iv))
cat(sprintf("Breusch-Pagan 검정(ITT 회귀): p = %.3f\n", bp$p.value))
cat(sprintf("실행 환경: %s, AER %s, sandwich %s, lmtest %s\n", R.version.string,
            packageVersion("AER"), packageVersion("sandwich"), packageVersion("lmtest")))
