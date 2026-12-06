# =====================================================================
# 제3권 『계량 인과추론』 제5장 [R Lab 5.1]
# 작은 실험의 추론: 같은 자료, 세 가지 p값
#
# 실습 단계
#   ① 가상의 소규모 실험 자료를 만든다(24명, 8명 처치).
#   ② 평균 차이와 세 가지 표준오차(고전적 OLS, Neyman, HC2 강건)를 계산하고
#      이분산 여부를 점검한다(Breusch-Pagan 검정).
#   ③ Fisher의 무작위화 검정으로 p값을 구해 t검정의 p값과 비교한다.
#   ④ (5.6절에서 읽기) 사전 소득을 공변량으로 넣은 회귀조정(Lin 방식)으로
#      표준오차가 얼마나 줄어드는지 본다.
#
# 자료: 가상 자료다. 실재하는 사업이나 사람과 관계가 없다.
# 본문에는 코드를 싣지 않았다. 이 스크립트를 처음부터 끝까지 실행하면
# 본문 상자의 출력이 그대로 나온다(ch05_rlab_5_1_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비 --------------------------------------------------
# 필요한 패키지가 없으면 설치한다(처음 한 번만 설치된다).
if (!requireNamespace("sandwich", quietly = TRUE)) install.packages("sandwich", repos = "https://cloud.r-project.org")
if (!requireNamespace("lmtest",   quietly = TRUE)) install.packages("lmtest", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(sandwich))   # 이분산 강건 표준오차(HC2)를 계산하는 패키지
suppressPackageStartupMessages(library(lmtest))     # 회귀계수 검정과 Breusch-Pagan 검정을 하는 패키지

# ---- ① 가상의 실험 자료 만들기 --------------------------------------
set.seed(505)                        # 난수를 고정해 누가 실행해도 같은 결과가 나오게 한다
n  <- 24                             # 실험 참여자 수
n1 <- 8                              # 처치집단 인원(나머지 16명은 통제집단)

x  <- round(rgamma(n, shape = 2, scale = 40))       # 사전 월소득(만 원). 오른쪽으로 긴 분포
y0 <- round(30 + 0.8 * x + rexp(n, rate = 1/25))    # 처치를 받지 않았을 때의 사후 월소득 Y(0)
tau_i <- round(5 + 0.25 * (x - mean(x)))            # 사람마다 다른 효과(사전소득이 높을수록 큼)
y1 <- y0 + tau_i                                    # 처치를 받았을 때의 사후 월소득 Y(1)

d  <- sample(rep(c(1, 0), c(n1, n - n1)))           # 무작위 배정: 24명 가운데 8명을 처치(1)
y  <- ifelse(d == 1, y1, y0)                        # 연구자가 실제로 관찰하는 결과
dat <- data.frame(id = 1:n, x = x, d = d, y = y)    # 분석용 자료(잠재적 결과는 담지 않는다)

cat("참 표본 평균처치효과(SATE):", mean(tau_i), "\n") # 가상 자료라서 정답을 알 수 있다

# ---- ② 평균 차이와 세 가지 표준오차 ---------------------------------
est <- mean(y[d == 1]) - mean(y[d == 0])            # 평균 차이(효과 추정치)

fit <- lm(y ~ d, data = dat)                        # 처치 더미 하나만 넣은 회귀(계수 = 평균 차이)
se_ols    <- sqrt(vcov(fit)["d", "d"])              # 고전적 OLS 표준오차(두 집단 분산이 같다고 가정)
se_neyman <- sqrt(var(y[d == 1]) / n1 + var(y[d == 0]) / (n - n1))  # Neyman의 보수적 표준오차
se_hc2    <- sqrt(vcovHC(fit, type = "HC2")["d", "d"])               # HC2 강건 표준오차

bp <- bptest(fit)                                   # Breusch-Pagan 검정: 오차의 분산이 처치에 따라 다른가

# ---- ③ Fisher의 무작위화 검정 ----------------------------------------
# 날카로운 귀무가설: 모든 사람에게 효과가 정확히 0이다.
# 이 가설이 맞다면 배정이 달라져도 각자의 결과 y는 그대로이므로,
# 배정만 다시 뽑아 가며 평균 차이를 계산하면 귀무가설 아래의 분포를 얻는다.
R <- 10000                                          # 다시 뽑을 배정의 수
diff_null <- replicate(R, {
  d_star <- sample(d)                               # 실제와 같은 방식(8명 처치)으로 배정을 다시 뽑는다
  mean(y[d_star == 1]) - mean(y[d_star == 0])       # 그 배정에서 얻었을 평균 차이
})
p_fisher <- mean(abs(diff_null) >= abs(est))        # 양측 p값: 관찰값만큼 또는 더 극단적인 비율

p_ols <- 2 * pt(-abs(est / se_ols), df = n - 2)     # 고전적 t검정 p값
p_hc2 <- 2 * pt(-abs(est / se_hc2), df = n - 2)     # HC2 강건 표준오차를 쓴 t검정 p값

# ---- ④ 공변량 조정(Lin 방식): 5.6절에서 읽는다 ------------------------
dat$xc <- dat$x - mean(dat$x)                       # 사전소득을 평균 0으로 맞춘다(중심화)
fit_lin <- lm(y ~ d * xc, data = dat)               # 처치, 사전소득, 둘의 상호작용을 모두 넣는다
se_lin  <- sqrt(vcovHC(fit_lin, type = "HC2")["d", "d"])   # 처치 계수의 HC2 표준오차
r_dx <- cor(dat$d, dat$x)                           # 처치와 사전소득의 상관(무작위 배정이면 0 근처).
                                                    # 설명변수가 처치와 공변량뿐이므로 다중공선성(VIF) 점검은 이 상관으로 대신한다

# ---- 결과 출력 --------------------------------------------------------
out <- data.frame(
  항목 = c("평균 차이(효과 추정치)", "표준오차: 고전적 OLS", "표준오차: Neyman",
          "표준오차: HC2 강건", "Breusch-Pagan p값",
          "p값: 고전적 t검정", "p값: HC2 t검정", "p값: Fisher 무작위화 검정",
          "회귀조정 추정치(Lin)", "회귀조정 HC2 표준오차", "처치-사전소득 상관"),
  값 = round(c(est, se_ols, se_neyman, se_hc2, bp$p.value,
              p_ols, p_hc2, p_fisher,
              coef(fit_lin)["d"], se_lin, r_dx), 3)
)
print(out, row.names = FALSE)

# 실행 환경 기록
cat("\n실행 환경: R ", R.version$major, ".", R.version$minor,
    ", sandwich ", as.character(packageVersion("sandwich")),
    ", lmtest ", as.character(packageVersion("lmtest")), "\n", sep = "")
