# =====================================================================
# 『계량 인과추론』 제4장 [R Lab 4.2] 실험으로 구조모형을 검증하기
#   - 가상의 근로장려금 실험 자료를 만들고,
#   ① 실험(무작위 배정)으로 근로장려금의 효과를 추정한다.
#   ② 통제집단 자료만으로 근로 선택 모형(이항 로짓)을 추정해
#      처치집단의 효과를 '예측'하고 실험 결과와 비교한다(모형 검증).
#      - 올바른 모형: 근로 경력(임금과 근로 선호에 함께 영향)을 포함
#      - 잘못된 모형: 근로 경력을 빠뜨림
#   ③ 검증을 통과한 모형으로 한 번도 시행하지 않은 새 제도의 효과를 예측한다.
# 자료의 성격: 모두 가상 자료(set.seed로 고정). 실재하는 제도·자료가 아니다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch04_rlab_4_2_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비 ------------------------------------------------
# 없으면 설치하고 불러온다(강건 표준오차 계산용).
for (pkg in c("sandwich", "lmtest")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages(library(sandwich))  # 이분산에 강건한 표준오차
suppressPackageStartupMessages(library(lmtest))    # coeftest(): 강건 표준오차로 계수 검정

set.seed(2026)      # 난수를 고정해 누구나 같은 결과를 얻게 한다
n <- 4000           # 표본 크기(가상의 저소득 가구 4,000곳)

# ---- 1. 가상 자료 만들기 ------------------------------------------
exper <- round(runif(n, 0, 10))                  # 근로 경력(년): 0~10
# 일하면 버는 월 소득(만 원). 경력이 길수록 높다.
earn  <- exp(4.6 + 0.06 * exper + rnorm(n, 0, 0.25))
B     <- 50                                       # 일하지 않을 때 받는 급여(만 원)

# 근로장려금 규칙: 소득의 20%, 월 30만 원 상한
credit_rule <- function(e, rate = 0.20, cap = 30) pmin(rate * e, cap)

# 참된 행동 모형(연구자는 모른다):
#   일할 때의 순효용 = -고정비용 + 0.02 x (일할 때 소득 - 쉬는 때 소득)
#                    + 0.25 x 경력(경력이 길수록 일을 더 선호) + 로지스틱 오차
true_v <- function(gain, exper) -3.5 + 0.02 * gain + 0.25 * exper

T <- rbinom(n, 1, 0.5)                            # 무작위 배정: 1 = 처치(근로장려금)
gain <- earn + T * credit_rule(earn) - B          # 일했을 때 늘어나는 소득
work <- rbinom(n, 1, plogis(true_v(gain, exper))) # 실제 근로 여부

dat <- data.frame(work, T, earn, exper, gain0 = earn - B)

# ---- ① 실험으로 추정한 효과 -------------------------------------
exp_fit <- lm(work ~ T, data = dat)               # 선형확률모형 = 평균 차이
ct <- coeftest(exp_fit, vcov = vcovHC(exp_fit, type = "HC2"))
cat("== ① 실험(무작위 배정)으로 추정한 효과 ==\n")
cat(sprintf("근로율: 통제 %.3f, 처치 %.3f\n",
            mean(dat$work[dat$T == 0]), mean(dat$work[dat$T == 1])))
cat(sprintf("근로장려금의 효과: %.3f (강건 SE %.3f, 95%% 신뢰구간 %.3f ~ %.3f)\n\n",
            ct["T", 1], ct["T", 2], ct["T", 1] - 1.96 * ct["T", 2], ct["T", 1] + 1.96 * ct["T", 2]))

# ---- ② 통제집단만으로 모형을 추정해 처치효과를 예측 --------------
ctrl <- subset(dat, T == 0)                      # 근로장려금을 받은 적 없는 자료
m_ok  <- glm(work ~ gain0 + exper, family = binomial, data = ctrl)  # 올바른 모형
m_bad <- glm(work ~ gain0,         family = binomial, data = ctrl)  # 경력을 빠뜨린 모형

# 처치집단 사람들에게 근로장려금이 있을 때와 없을 때의 근로 확률 차이를 평균
predict_effect <- function(model, d, rate = 0.20, cap = 30) {
  d1 <- d; d1$gain0 <- d$gain0 + credit_rule(d$earn, rate, cap)
  mean(predict(model, d1, type = "response") - predict(model, d, type = "response"))
}
trt <- subset(dat, T == 1)

cat("== ② 통제집단으로 추정한 모형의 예측 vs 실험 ==\n")
cat(sprintf("소득 계수: 올바른 모형 %.4f, 잘못된 모형 %.4f (참값 0.0200)\n",
            coef(m_ok)["gain0"], coef(m_bad)["gain0"]))
cat(sprintf("통제집단 근로율 적합: 실제 %.3f, 올바른 %.3f, 잘못된 %.3f\n",
            mean(ctrl$work), mean(fitted(m_ok)), mean(fitted(m_bad))))
cat(sprintf("예측 효과: 올바른 모형 %.3f, 잘못된 모형 %.3f (실험 %.3f)\n\n",
            predict_effect(m_ok, trt), predict_effect(m_bad, trt), ct["T", 1]))

# 기본 가정 점검: 두 설명변수의 다중공선성(VIF = 1/(1 - R^2))
r2 <- summary(lm(gain0 ~ exper, data = ctrl))$r.squared
cat(sprintf("[점검] 소득 차이와 경력의 상관 %.2f, VIF %.2f\n\n",
            cor(ctrl$gain0, ctrl$exper), 1 / (1 - r2)))

# ---- ③ 새 제도(지급률 40%, 상한 50만 원)의 사전 예측 --------------
cat("== ③ 시행한 적 없는 새 제도(40%, 상한 50만 원)의 예측 ==\n")
cat(sprintf("올바른 모형 %.3f, 잘못된 모형 %.3f\n",
            predict_effect(m_ok, dat, 0.40, 50), predict_effect(m_bad, dat, 0.40, 50)))
# 참고: 참된 모형에서 계산한 새 제도의 효과(현실에서는 알 수 없다)
g_new <- dat$gain0 + credit_rule(dat$earn, 0.40, 50)
truth <- mean(plogis(true_v(g_new, dat$exper)) - plogis(true_v(dat$gain0, dat$exper)))
cat(sprintf("(참고) 참된 효과 %.3f\n", truth))

# 실행 환경 기록
cat(sprintf("\n[환경] %s, sandwich %s, lmtest %s\n", R.version.string,
            packageVersion("sandwich"), packageVersion("lmtest")))
