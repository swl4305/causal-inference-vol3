# ==============================================================================
# 『AI 시대 정책평가 시리즈 제3권: 계량 인과추론』
# 제9장 도구변수와 LATE
# R Lab 9.2 「공변량을 넣은 2단계 최소제곱은 누구의 효과인가」 (9.7절)
# ------------------------------------------------------------------------------
# 실습 단계
#   ① OLS로 교육 수익률을 추정한다(공변량 포함).
#   ② 대학 근접성을 도구로 2단계 최소제곱(2SLS)을 추정한다.
#      1단계 계수와 F, 이분산에 강건한 표준오차를 함께 본다.
#   ③ 공변량을 '선형으로' 넣은 2SLS, 공변량 셀 더미를 통제한 2SLS,
#      셀마다 1단계를 따로 허용한 포화 2SLS(Angrist & Imbens 1995 방식:
#      도구×셀 상호작용을 도구로, 셀 더미를 통제)를 비교한다.
#      그리고 각 2SLS가 셀별 효과(셀별 Wald 추정치)를 어떤 가중치로
#      섞은 값인지 직접 계산해 확인한다.
#   ④ ivDiag 패키지로 유효 F, Anderson-Rubin(AR) 신뢰구간, tF 결과를 본다.
#
# 자료의 성격: 패키지 공개 자료(가상 자료 아님)
#   ivreg 패키지의 SchoolingReturns (3,010명 x 22개 변수)
#   패키지 문서(?ivreg::SchoolingReturns)의 설명:
#   - "Data from the U.S. National Longitudinal Survey of Young Men (NLSYM)
#      in 1976 but using some variables dating back to earlier years."
#   - NLSYM은 1966년 14-24세 남성 5,525명으로 시작했다. Card(1995)는 1976년
#     조사 자료를 썼고, 그 해 남아 있던 3,694명 가운데 임금과 교육 정보가
#     모두 있는 3,010명이 이 자료다.
#   - 출처: Verbeek(2004) A Guide to Modern Econometrics 2판의 보충자료이며,
#     Card(1995) "Using Geographical Variation in College Proximity to
#     Estimate the Return to Schooling"에 바탕을 둔다.
#   (같은 Card 자료가 wooldridge::card 에도 있다. 여기서는 ivreg 판을 쓴다.)
#
# 기호
#   실제 처치 D = 1976년 교육 연수(education)
#   도구     Z = 성장기(1966년) 거주지 근처에 4년제 대학이 있었는가(nearcollege, 1=예)
#   결과     Y = 1976년 시간당 임금(센트)의 로그
#   공변량   연령·연령제곱, 흑인, 남부 거주(1966), 대도시(SMSA) 거주(1966)
#            (1976년 거주지는 교육의 결과일 수 있어 1966년 거주지를 쓴다)
#
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch09_rlab_9_2_output.txt와 대조).
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ------------------------------------------------
pkgs <- c("ivreg", "sandwich", "ivDiag", "ivmodel")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages({
  library(ivreg)     # 2SLS 추정(ivreg 함수)과 SchoolingReturns 자료
  library(sandwich)  # 이분산에 강건한 분산 추정(vcovHC)
  library(ivDiag)    # 도구변수 진단: 유효 F, AR 신뢰구간, tF
  library(ivmodel)   # LIML 추정(약한 도구 점검용)
})
set.seed(10)         # ivDiag의 부트스트랩 결과를 고정하기 위한 씨앗값

# ---- 1. 자료 준비 ------------------------------------------------------------
data("SchoolingReturns", package = "ivreg")
d <- SchoolingReturns
d$Y     <- log(d$wage)                          # 결과 Y: 로그 시간당 임금
d$D     <- d$education                          # 실제 처치 D: 교육 연수
d$Z     <- as.numeric(d$nearcollege == "yes")   # 도구 Z: 근처 4년제 대학(1/0)
d$black <- as.numeric(d$ethnicity == "afam")    # 흑인(1/0)
d$s66   <- as.numeric(d$south66 == "yes")       # 1966년 남부 거주(1/0)
d$m66   <- as.numeric(d$smsa66 == "yes")        # 1966년 대도시 거주(1/0)
d$age2  <- d$age^2                              # 연령 제곱

# 강건 표준오차(HC1)로 계수와 표준오차를 뽑는 작은 함수
rob <- function(m, v) {
  V <- sandwich::vcovHC(m, type = "HC1")
  c(b = unname(coef(m)[v]), se = sqrt(V[v, v]))
}

cat("==============================================================\n")
cat(" R Lab 9.2  공변량을 넣은 2SLS는 누구의 효과인가\n")
cat("==============================================================\n")
cat(sprintf("자료: ivreg::SchoolingReturns (Card 1995, NLSYM 1976), n = %d\n", nrow(d)))
cat("D = 교육 연수, Z = 근처 4년제 대학(1=예), Y = 로그 시간당 임금\n")
cat(sprintf("Z=1 비율 = %.3f,  평균 교육 연수: Z=1 %.2f년 / Z=0 %.2f년\n",
            mean(d$Z), mean(d$D[d$Z == 1]), mean(d$D[d$Z == 0])))

# ---- ① OLS ------------------------------------------------------------------
X <- "age + age2 + black + s66 + m66"                 # 공통 공변량
m_ols <- lm(as.formula(paste("Y ~ D +", X)), data = d)  # OLS
r_ols <- rob(m_ols, "D")

# ---- ② 2SLS: 1단계, 축약형, 2SLS --------------------------------------------
m_fs  <- lm(as.formula(paste("D ~ Z +", X)), data = d)  # 1단계: D를 Z와 공변량에
m_rf  <- lm(as.formula(paste("Y ~ Z +", X)), data = d)  # 축약형: Y를 Z와 공변량에
m_iv  <- ivreg(as.formula(paste("Y ~ D +", X, "| Z +", X)), data = d)  # 2SLS
r_fs  <- rob(m_fs, "Z")
r_rf  <- rob(m_rf, "Z")
r_iv  <- rob(m_iv, "D")
F_rob <- (r_fs["b"] / r_fs["se"])^2                         # 강건 1단계 F(도구 1개: t^2)
F_con <- unname(summary(m_fs)$coefficients["Z", "t value"]^2)  # 통상(동분산) F

cat("\n[① OLS] 공변량: 연령·연령제곱, 흑인, 남부(1966), 대도시(1966)\n")
cat(sprintf("  OLS 교육 수익률            %.4f (강건 SE %.4f)\n", r_ols["b"], r_ols["se"]))
cat("\n[② 2SLS] 도구 Z = 근처 4년제 대학\n")
cat(sprintf("  1단계: Z -> D              %.4f (강건 SE %.4f)\n", r_fs["b"], r_fs["se"]))
cat(sprintf("  1단계 F                    강건 %.1f / 통상 %.1f\n", F_rob, F_con))
cat(sprintf("  축약형: Z -> Y             %.4f (강건 SE %.4f)\n", r_rf["b"], r_rf["se"]))
cat(sprintf("  2SLS 교육 수익률           %.4f (강건 SE %.4f)\n", r_iv["b"], r_iv["se"]))
cat(sprintf("  2SLS 95%% 신뢰구간(Wald)    [%.4f, %.4f]\n",
            r_iv["b"] - 1.96 * r_iv["se"], r_iv["b"] + 1.96 * r_iv["se"]))
cat(sprintf("  검산: 축약형 / 1단계       %.4f\n", r_rf["b"] / r_fs["b"]))

# ---- ③ 공변량을 넣는 세 가지 방식 비교 --------------------------------------
# 셀: 남부(1966) x 대도시(1966) x 흑인 -> 최대 8개 셀
# ③에서는 셀 분해가 정확히 맞아떨어지도록 연령은 넣지 않는다.
# (그래서 ③의 추정치는 연령을 통제한 ②와 조금 다르다)
# 교육 연수는 여러 값을 갖는 처치이므로 셀별 Wald는 셀 안의 '평균 인과 반응'
# (Angrist & Imbens 1995의 ACR, 교육 1년의 가중평균 효과)으로 읽는다.
# 셀 이름: S=남부, M=대도시, B=흑인 (1=예, 0=아니오). 예) S1-M0-B1
d$cell <- factor(sprintf("S%d-M%d-B%d", d$s66, d$m66, d$black))
cells  <- levels(d$cell)

# 셀별 통계: 크기, Z의 분산, 1단계(pi), 축약형(rho), Wald(rho/pi)
cv <- function(a, b) mean((a - mean(a)) * (b - mean(b)))   # 셀 안 공분산(분모 n)
tab <- do.call(rbind, lapply(cells, function(k) {
  s  <- d[d$cell == k, ]
  vz <- cv(s$Z, s$Z)
  pi_k  <- if (vz > 0) cv(s$D, s$Z) / vz else NA      # 셀별 1단계 계수
  rho_k <- if (vz > 0) cv(s$Y, s$Z) / vz else NA      # 셀별 축약형 계수
  data.frame(cell = k, n = nrow(s), n_z1 = sum(s$Z), vz = vz,
             pi = pi_k, rho = rho_k, wald = rho_k / pi_k)
}))
ok <- tab$vz > 0                    # 셀 안에서 Z가 변하는 셀만 효과를 식별한다

# 이론 가중치(셀 더미로 공변량을 '포화'시켰을 때 정확히 성립한다)
#  (b) Z 하나 + 셀 더미 통제:      w ∝ n x Var(Z|셀) x pi
#  (c) Z x 셀 도구 + 셀 더미(포화): w ∝ n x Var(Z|셀) x pi^2
#  -> 사람 수가 많고, 셀 안에서 Z가 고르게 나뉘고, 1단계(Z가 교육 연수를
#     늘리는 정도, 곧 순응의 강도)가 큰
#     셀이 큰 가중치를 받는다. 2SLS는 '전체 평균 효과'가 아니라 순응이 강한
#     셀 쪽으로 기운 가중평균이다. (a)처럼 공변량을 선형으로만 넣으면 이런
#     볼록 가중평균 해석이 일반적으로는 보장되지 않는다.
tab$w_b <- 0; tab$w_c <- 0
tab$w_b[ok] <- with(tab[ok, ], n * vz * pi)   / sum(with(tab[ok, ], n * vz * pi))
tab$w_c[ok] <- with(tab[ok, ], n * vz * pi^2) / sum(with(tab[ok, ], n * vz * pi^2))
tab$share   <- tab$n / sum(tab$n)                # 표본 비중(사람 수 비중)

# (a) 공변량을 선형(가법)으로 넣은 2SLS
m_a <- ivreg(Y ~ D + s66 + m66 + black | Z + s66 + m66 + black, data = d)
# (b) 셀 더미 통제 + 도구 Z 하나
m_b <- ivreg(Y ~ D + cell | Z + cell, data = d)
# (c) 포화: 셀 더미 통제 + 도구 Z x 셀(Z가 변하는 셀만)
for (k in cells[ok]) d[[paste0("ZC_", gsub("-", "", k))]] <- d$Z * (d$cell == k)
zc  <- paste0("ZC_", gsub("-", "", cells[ok]))
m_c <- ivreg(as.formula(paste("Y ~ D + cell | cell +", paste(zc, collapse = " + "))),
             data = d)
r_a <- rob(m_a, "D"); r_b <- rob(m_b, "D"); r_c <- rob(m_c, "D")

# 1단계 강도: (a)(b)는 Z 하나의 강건 F, (c)는 Z x 셀 도구들의 결합 강건 F
fs_F <- function(f, zs) {
  m <- lm(f, data = d); V <- sandwich::vcovHC(m, type = "HC1")
  b <- coef(m)[zs]; as.numeric(t(b) %*% solve(V[zs, zs]) %*% b) / length(zs)
}
F_a <- fs_F(D ~ Z + s66 + m66 + black, "Z")
F_b <- fs_F(D ~ Z + cell, "Z")
F_c <- fs_F(as.formula(paste("D ~ cell +", paste(zc, collapse = " + "))), zc)

cat("\n[③-1] 셀별 1단계와 효과, 그리고 2SLS가 주는 가중치\n")
cat("  (셀 이름: S=남부 거주 1966, M=대도시 거주 1966, B=흑인; 1=예, 0=아니오)\n")
cat("  셀(S-M-B)     n   Z=1   1단계    Wald 표본비중   w(b)   w(c)\n")
for (i in seq_len(nrow(tab))) with(tab[i, ], cat(sprintf(
  "  %-8s  %5d %5d %7s %7s %9.3f %6.3f %6.3f\n",
  cell, n, n_z1,
  ifelse(is.na(pi), "  -", sprintf("%.3f", pi)),
  ifelse(is.na(wald), "  -", sprintf("%.3f", wald)),
  share, w_b, w_c)))
cat("  (Z가 셀 안에서 변하지 않는 셀은 효과를 식별하지 못해 가중치가 0이다)\n")

cat("\n[③-2] 공변량을 넣는 방식에 따른 2SLS 교육 수익률\n")
cat(sprintf("  (a) 공변량 선형(가법) 통제     %.4f (강건 SE %.4f), 1단계 F %.1f\n",
            r_a["b"], r_a["se"], F_a))
cat(sprintf("  (b) 셀 더미 통제, 도구 Z 1개   %.4f (강건 SE %.4f), 1단계 F %.1f\n",
            r_b["b"], r_b["se"], F_b))
cat(sprintf("  (c) 포화: 도구 Z x 셀 %d개      %.4f (강건 SE %.4f), 결합 1단계 F %.1f\n",
            length(zc), r_c["b"], r_c["se"], F_c))
# (c') 같은 포화 설정을 LIML로 다시 추정한다.
#      도구가 많고 일부가 약하면 2SLS는 OLS 쪽으로 끌린다(9.8절). LIML은 덜 끌린다.
m_liml <- ivmodel(Y = d$Y, D = d$D, Z = as.matrix(d[, zc]),
                  X = model.matrix(~ cell, data = d)[, -1], heteroSE = TRUE)
cat(sprintf("  (c') 같은 포화 설정의 LIML      %.4f (강건 SE %.4f)\n",
            m_liml$LIML$point.est, m_liml$LIML$std.err))
cat(sprintf("  검산: 셀별 Wald의 w(b) 가중평균 = %.4f, w(c) 가중평균 = %.4f\n",
            sum(tab$w_b[ok] * tab$wald[ok]), sum(tab$w_c[ok] * tab$wald[ok])))
cat(sprintf("  참고: 셀별 Wald의 표본비중 가중평균 = %.4f\n",
            sum(tab$share[ok] * tab$wald[ok]) / sum(tab$share[ok])))

# ---- ④ ivDiag: 유효 F, AR 신뢰구간, tF ---------------------------------------
cat("\n[④] ivDiag 진단 (②와 같은 설정)\n")
invisible(capture.output(        # 진행 메시지는 숨긴다
dg <- ivDiag(data = d, Y = "Y", D = "D", Z = "Z",
             controls = c("age", "age2", "black", "s66", "m66"),
             bootstrap = TRUE, nboots = 1000, parallel = FALSE, seed = 10)
))
fst <- dg$F_stat                         # 1단계 F 통계량들(통상·강건·부트스트랩·유효)
cat(sprintf("  1단계 F: 통상 %.1f / 강건 %.1f / 부트스트랩 %.1f / 유효(Olea-Pflueger) %.1f\n",
            fst["F.standard"], fst["F.robust"], fst["F.bootstrap"], fst["F.effective"]))
ar <- dg$AR
cat(sprintf("  AR 검정(H0: 효과=0)  F = %.2f, p = %.4f\n", ar$Fstat["F"], ar$Fstat["p"]))
cat(sprintf("  AR 95%% 신뢰구간       %s\n", ar$ci.print))
tf <- dg$tF
cat(sprintf("  tF 절차: F = %.1f, 보정 임계값 = %.2f, t = %.2f, 95%% CI [%.4f, %.4f], p = %.4f\n",
            tf["F"], tf["cF"], tf["t"], tf["CI2.5%"], tf["CI97.5%"], tf["p-value"]))
