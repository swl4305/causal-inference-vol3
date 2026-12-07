# ==============================================================================
# 『계량 인과추론』 제7장 [R Lab 7.1] 같은 가정, 다섯 가지 추정량: NSW 직업훈련 자료
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 단순 비교와 공변량 회귀(강건 표준오차, VIF, Breusch–Pagan 검정)
#   ② 성향점수 추정과 공통 분포범위·균형(표준화 평균차이) 점검
#   ③ 성향점수 매칭(1:1 최근접, 캘리퍼 0.2), 역확률 가중(ATT), 이중강건(AIPW형 ATT)
#   ④ 실험 기준치(1,794달러)와 비교하고, 1975년 소득으로 위약 검정
# 자료: MatchIt 패키지에 들어 있는 lalonde 자료(NSW 처치집단 185명 + CPS-3 비교 집단 429명).
#       공개 자료이며 Dehejia & Wahba(1999)가 분석한 표본의 일부다. MatchIt 도움말은 비교 집단을
#       PSID로 적지만, Ho 외(2011, 각주 1)와 Dehejia의 자료 배포 페이지에 따르면 CPS-3(429명)이다.
# 실험 기준치 1,794달러: 같은 185명을 NSW 실험 통제집단과 비교한 값(Imbens & Xu, 2025).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch07_rlab_7_1_output.txt와 대조).
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------------------
pkgs <- c("MatchIt", "sandwich", "lmtest", "car")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(MatchIt))   # 매칭과 lalonde 자료
suppressPackageStartupMessages(library(sandwich))  # 강건 표준오차
suppressPackageStartupMessages(library(lmtest))  # coeftest(), bptest()
suppressPackageStartupMessages(library(car))     # vif()

set.seed(2026)     # 부트스트랩 결과를 고정한다
data("lalonde", package = "MatchIt")
d <- lalonde
d$black  <- as.numeric(d$race == "black")    # 인종을 0/1 변수로 바꾼다
d$hispan <- as.numeric(d$race == "hispan")
benchmark <- 1794                             # 실험 기준치(달러)

cat("표본: 처치", sum(d$treat == 1), "명, 비교", sum(d$treat == 0), "명\n")

# 공변량 목록: 처치 이전에 정해진 특성만 쓴다
xs <- c("age", "educ", "black", "hispan", "married", "nodegree", "re74", "re75")
f_out <- as.formula(paste("re78 ~ treat +", paste(xs, collapse = " + ")))
f_ps  <- as.formula(paste("treat ~", paste(xs, collapse = " + ")))

# ---- ① 단순 비교와 회귀 ------------------------------------------------------
naive <- mean(d$re78[d$treat == 1]) - mean(d$re78[d$treat == 0])  # 평균의 차이

ols <- lm(f_out, data = d)                                    # 공변량 회귀
ols_rob <- coeftest(ols, vcov = vcovHC(ols, type = "HC2"))    # 강건 표준오차

# ---- ② 성향점수와 공통 분포범위·균형 ----------------------------------------
ps_fit <- glm(f_ps, data = d, family = binomial)    # 로짓으로 성향점수 추정
d$ps <- fitted(ps_fit)

# 처치집단의 성향점수 최솟값보다 낮은 비교 집단 = 처치집단과 짝이 될 수 없는 사람
n_below <- sum(d$ps[d$treat == 0] < min(d$ps[d$treat == 1]))

# 표준화 평균차이(SMD): (처치 평균 - 비교 평균) / 매칭 전 처치집단의 표준편차
# 분모를 매칭 전 값으로 고정해야 매칭·가중 전후의 SMD 변화가 평균 차이의 변화만 나타낸다.
sd_pre <- sapply(xs, function(v) sd(d[[v]][d$treat == 1]))   # 변수별 매칭 전 처치집단 표준편차
smd <- function(v, dat, w = rep(1, nrow(dat))) {
  x <- dat[[v]]; t <- dat$treat
  m1 <- weighted.mean(x[t == 1], w[t == 1]); m0 <- weighted.mean(x[t == 0], w[t == 0])
  (m1 - m0) / sd_pre[[v]]
}
smd_before <- sapply(xs, function(v) smd(v, d))

# ---- ③ 매칭, 가중, 이중강건 --------------------------------------------------
# (가) 1:1 최근접 성향점수 매칭, 비복원, 캘리퍼 0.2(성향점수 로짓의 표준편차 단위)
m_out <- matchit(f_ps, data = d, method = "nearest", distance = "glm",
                 link = "linear.logit", caliper = 0.2, ratio = 1)
md <- match.data(m_out)
smd_match <- sapply(xs, function(v) smd(v, md, md$weights))
psm <- lm(re78 ~ treat, data = md, weights = weights)
psm_rob <- coeftest(psm, vcov = vcovCL(psm, cluster = ~subclass))  # 짝 단위 군집 표준오차

# (나) ATT용 역확률 가중: 처치집단 1, 비교 집단 e/(1-e)
d$w_att <- ifelse(d$treat == 1, 1, d$ps / (1 - d$ps))
smd_ipw <- sapply(xs, function(v) smd(v, d, d$w_att))
ipw <- lm(re78 ~ treat, data = d, weights = w_att)
ipw_rob <- coeftest(ipw, vcov = vcovHC(ipw, type = "HC2"))  # 성향점수 추정 오차는 무시한 근사

# (다) 이중강건(AIPW형) ATT: 비교 집단으로 결과모형을 세우고, 그 잔차를 가중해 보정
dr_att <- function(dd) {
  ps <- fitted(glm(f_ps, data = dd, family = binomial))
  m0 <- lm(as.formula(paste("re78 ~", paste(xs, collapse = " + "))), data = dd[dd$treat == 0, ])
  mu0 <- predict(m0, newdata = dd)            # 모든 사람의 '처치를 안 받았을 때' 예측값
  w <- ps / (1 - ps)
  t1 <- dd$treat == 1; t0 <- dd$treat == 0
  mean(dd$re78[t1] - mu0[t1]) - sum(w[t0] * (dd$re78[t0] - mu0[t0])) / sum(w[t0])
}
dr <- dr_att(d)
boot_dr <- replicate(1000, dr_att(d[sample(nrow(d), replace = TRUE), ]))  # 부트스트랩 1,000회

# ---- ④ 결과 정리 -------------------------------------------------------------
res <- data.frame(
  방법 = c("단순 비교", "공변량 회귀", "성향점수 매칭", "역확률 가중(ATT)", "이중강건(ATT)"),
  추정치 = round(c(naive, ols_rob["treat", 1], psm_rob["treat", 1], ipw_rob["treat", 1], dr)),
  표준오차 = round(c(NA, ols_rob["treat", 2], psm_rob["treat", 2], ipw_rob["treat", 2], sd(boot_dr)))
)
cat("\n[효과 추정치(1978년 소득, 달러) — 실험 기준치 1,794]\n"); print(res, row.names = FALSE)

cat("\n[공통 분포범위] 처치집단 성향점수 범위:", round(range(d$ps[d$treat == 1]), 3),
    "| 처치집단 최솟값보다 낮은 비교 집단:", n_below, "명 /", sum(d$treat == 0), "명\n")
cat("[매칭] 짝을 찾은 처치집단:", sum(md$treat == 1), "명 / 185명\n")
cat("[균형] |SMD| 최댓값  매칭 전:", round(max(abs(smd_before)), 2),
    " 매칭 후:", round(max(abs(smd_match)), 2), " 가중 후:", round(max(abs(smd_ipw)), 2), "\n")
cat("[균형] 매칭 전 SMD:", paste(names(smd_before), round(smd_before, 2), sep = "=", collapse = " "), "\n")

# 회귀의 기본 가정 점검
cat("\n[회귀 진단] VIF 최댓값:", round(max(vif(ols)), 2),
    "| Breusch–Pagan p값:", signif(bptest(ols)$p.value, 3), "\n")

# ---- ⑤ 위약 검정: 1975년 소득(훈련 이전)을 결과로 ------------------------------
xs_p <- setdiff(xs, "re75")                                   # re75는 결과이므로 공변량에서 뺀다
f_ps_p <- as.formula(paste("treat ~", paste(xs_p, collapse = " + ")))
ps_p <- fitted(glm(f_ps_p, data = d, family = binomial))
w_p <- ifelse(d$treat == 1, 1, ps_p / (1 - ps_p))
pl_ols_fit <- lm(as.formula(paste("re75 ~ treat +", paste(xs_p, collapse = " + "))), data = d)
pl_ols <- coeftest(pl_ols_fit, vcov = vcovHC(pl_ols_fit, type = "HC2"))["treat", 1:2]
m_p <- matchit(f_ps_p, data = d, method = "nearest", link = "linear.logit", caliper = 0.2)
md_p <- match.data(m_p)
pl_psm_fit <- lm(re75 ~ treat, data = md_p, weights = weights)
pl_psm <- coeftest(pl_psm_fit, vcov = vcovCL(pl_psm_fit, cluster = ~subclass))["treat", 1:2]
pl_ipw_fit <- lm(re75 ~ treat, data = d, weights = w_p)
pl_ipw <- coeftest(pl_ipw_fit, vcov = vcovHC(pl_ipw_fit, type = "HC2"))["treat", 1:2]
cat("\n[위약 검정] 1975년 소득에 대한 '효과'(참값 0), 괄호는 표준오차\n",
    " 회귀", round(pl_ols[1]), "(", round(pl_ols[2]), ")",
    "| 매칭", round(pl_psm[1]), "(", round(pl_psm[2]), ")",
    "| 역확률 가중", round(pl_ipw[1]), "(", round(pl_ipw[2]), ")\n")

cat("\n[실행 환경]", R.version.string, "| MatchIt", as.character(packageVersion("MatchIt")),
    "| sandwich", as.character(packageVersion("sandwich")), "\n")
