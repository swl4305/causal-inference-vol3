# ==============================================================================
# 『계량 인과추론』 제8장 [R Lab 8.1](보조 사이트) 가정 없는 경계를 손으로 계산하기
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 가상의 취업 지원 사업 자료(참여자 취업률 약 60%, 비참여자 약 50%)를 만든다
#   ② 가정 없는 경계(Manski 경계): ATT와 ATE의 하한·상한을 계산한다
#   ③ 단조 처치선택(MTS)과 단조 처치반응(MTR)을 하나씩 더하며 경계가 어떻게 좁아지는지 본다
#   ④ 부트스트랩으로 경계 양 끝의 표준오차를 구하고 Imbens–Manski 신뢰구간을 계산한다
#   ⑤ 폭이 표본마다 달라지는 MTS 경계에서 Stoye(2009) 신뢰구간을 계산해 Imbens–Manski와 비교한다
#      (두 신뢰구간의 식은 보조 웹 [심화 8.2], 2026-12-07 추가)
# 자료: 이 스크립트가 만든 가상 자료(set.seed로 고정).
# 본문에는 코드를 싣지 않았다. 실행 결과는 ch08_rlab_8_1_output.txt와 대조한다.
# ==============================================================================

set.seed(2026)                         # 결과를 고정한다
n  <- 2000
D  <- rbinom(n, 1, 0.3)                # 참여 여부(약 30% 참여)
Y  <- rbinom(n, 1, ifelse(D == 1, 0.60, 0.50))   # 1년 안 취업 여부
cat("표본:", n, "명 | 참여자:", sum(D), "명\n")

bounds <- function(Y, D) {
  p1 <- mean(D); p0 <- 1 - p1
  m1 <- mean(Y[D == 1]); m0 <- mean(Y[D == 0])    # 관찰된 집단별 취업률
  naive <- m1 - m0
  # ATT: 빈칸 E[Y(0)|D=1]이 0~1 어디든 될 수 있다
  att <- c(m1 - 1, m1 - 0)
  # ATE: 두 빈칸 E[Y(1)|D=0], E[Y(0)|D=1]이 각각 0~1
  ate <- c(m1 * p1 - m0 * p0 - p1, m1 * p1 - m0 * p0 + p0)
  # MTS(참여자는 원래 결과가 비참여자보다 나쁘지 않다): ATE 상한이 단순 비교로 내려온다
  ate_mts <- c(ate[1], naive)
  # MTR(참여는 결과를 나쁘게 하지 않는다): ATE 하한이 0으로 올라온다
  ate_mtr <- c(0, ate[2])
  ate_both <- c(0, naive)
  list(naive = naive, att = att, ate = ate, ate_mts = ate_mts,
       ate_mtr = ate_mtr, ate_both = ate_both, m1 = m1, m0 = m0, p1 = p1)
}
b <- bounds(Y, D)
cat(sprintf("\n관찰된 취업률: 참여자 %.3f, 비참여자 %.3f | 단순 비교 %.3f\n", b$m1, b$m0, b$naive))
pr <- function(lab, v) cat(sprintf("  %-28s [%6.3f, %6.3f]  폭 %.3f\n", lab, v[1], v[2], diff(v)))
cat("\n[경계]\n")
pr("ATT, 가정 없음", b$att)
pr("ATE, 가정 없음", b$ate)
pr("ATE, MTS", b$ate_mts)
pr("ATE, MTR", b$ate_mtr)
pr("ATE, MTS + MTR", b$ate_both)

# ---- Imbens–Manski 신뢰구간(ATE, 가정 없음) ------------------------------------
B <- 1000
bs <- t(replicate(B, { i <- sample.int(n, n, replace = TRUE); bounds(Y[i], D[i])$ate }))
se <- apply(bs, 2, sd)
width <- diff(b$ate)
# 임계값 c: Φ(c + 폭/max(se)) − Φ(−c) = 0.95 를 푼다
f <- function(c) pnorm(c + width / max(se)) - pnorm(-c) - 0.95
c_im <- uniroot(f, c(1.6, 2))$root
cat(sprintf("\n[Imbens–Manski] 경계 양 끝의 표준오차 %.4f, %.4f | 임계값 %.3f\n", se[1], se[2], c_im))
cat(sprintf("  모수에 대한 95%% 신뢰구간: [%.3f, %.3f]\n", b$ate[1] - c_im * se[1], b$ate[2] + c_im * se[2]))
cat(sprintf("  식별집합 전체에 대한 95%% 신뢰구간(1.96): [%.3f, %.3f]\n",
            b$ate[1] - 1.96 * se[1], b$ate[2] + 1.96 * se[2]))
# ---- Stoye 신뢰구간(ATE, MTS 경계) --------------------------------------------
# 가정 없는 ATE 경계는 폭이 언제나 1(= 참여 비율 + 비참여 비율)이어서 표본마다 변하지 않는다.
# 그래서 두 끝의 추정 오차가 완전히 같이 움직이고(상관 1), Stoye 신뢰구간은 Imbens–Manski와 같아진다.
# 두 방법의 차이를 보려고 폭이 표본에 따라 달라지는 MTS 경계 [하한, 단순 비교]를 쓴다.
bs_mts <- t(replicate(B, { i <- sample.int(n, n, replace = TRUE); bounds(Y[i], D[i])$ate_mts }))
se_l <- sd(bs_mts[, 1]); se_u <- sd(bs_mts[, 2]); rho <- cor(bs_mts[, 1], bs_mts[, 2])
lo <- b$ate_mts[1]; up <- b$ate_mts[2]; wid <- up - lo

# 두 끝의 표준화 오차 (Z_l, Z_u)가 상관 rho인 이변량 정규분포를 따른다고 보고,
# 하한·상한 각각에서 참값을 포함할 확률(Stoye 2009의 식 (4)·(5))을 적분으로 계산한다.
#   하한이 참값일 때: Pr(Z_l >= -c_l, Z_u <= c_u + 폭/se_u)
#   상한이 참값일 때: Pr(Z_u >= -c_u, Z_l <= c_l + 폭/se_l)
p_joint <- function(a, b, r) {          # Pr(Z1 >= a, Z2 <= b), corr(Z1, Z2) = r
  if (r > 0.9999) return(max(0, pnorm(b) - pnorm(a)))
  integrate(function(z) dnorm(z) * pnorm((b - r * z) / sqrt(1 - r^2)), a, Inf)$value
}
cover_l <- function(cl, cu, w) p_joint(-cl, cu + w / se_u, rho)
cover_u <- function(cl, cu, w) p_joint(-cu, cl + w / se_l, rho)
# 주어진 c_l에서 두 조건을 모두 만족하는 가장 작은 c_u를 찾고,
# 구간의 길이 se_l*c_l + se_u*c_u가 가장 짧아지는 c_l을 고른다.
stoye_c <- function(w, level = 0.95) {
  cu_min <- function(cl) {
    g1 <- function(cu) cover_l(cl, cu, w) - level
    g2 <- function(cu) cover_u(cl, cu, w) - level
    if (g1(10) < 0 || g2(10) < 0) return(Inf)            # 이 c_l로는 조건을 채울 수 없다
    r1 <- if (g1(-5) >= 0) -5 else uniroot(g1, c(-5, 10))$root
    r2 <- if (g2(-5) >= 0) -5 else uniroot(g2, c(-5, 10))$root
    max(r1, r2)
  }
  obj <- function(cl) { cu <- cu_min(cl); if (is.infinite(cu)) 1e6 else se_l * cl + se_u * cu }
  cl <- optimize(obj, c(0, 4))$minimum
  c(cl = cl, cu = cu_min(cl))
}
im_c <- function(w, level = 0.95) {     # Imbens–Manski 임계값(앞과 같은 식)
  uniroot(function(c) pnorm(c + w / max(se_l, se_u)) - pnorm(-c) - level, c(0, 3))$root
}
cs <- stoye_c(wid); ci <- im_c(wid)
cat(sprintf("\n[Stoye와 Imbens–Manski 비교] ATE, MTS 경계 [%.3f, %.3f] (폭 %.3f)\n", lo, up, wid))
cat(sprintf("  양 끝의 표준오차 %.4f, %.4f | 두 끝 추정치의 상관 %.3f\n", se_l, se_u, rho))
cat(sprintf("  Imbens–Manski: 임계값 %.3f | 95%% 신뢰구간 [%.3f, %.3f]\n", ci, lo - ci * se_l, up + ci * se_u))
cat(sprintf("  Stoye:         임계값 하한 %.3f, 상한 %.3f | 95%% 신뢰구간 [%.3f, %.3f]\n",
            cs["cl"], cs["cu"], lo - cs["cl"] * se_l, up + cs["cu"] * se_u))
# 폭이 표준오차 수준으로 좁다고 가정하면(같은 표준오차·상관 사용) 두 방법이 갈라진다
for (w in c(0.02, 0)) {
  cs2 <- stoye_c(w); ci2 <- im_c(w)
  cat(sprintf("  (가정) 폭 %.2f일 때 임계값: Imbens–Manski %.3f | Stoye 하한 %.3f, 상한 %.3f\n",
              w, ci2, cs2["cl"], cs2["cu"]))
}

cat("\n[실행 환경]", R.version.string, "\n")
