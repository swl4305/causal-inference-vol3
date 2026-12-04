# ==============================================================================
# 『계량 인과추론』 제8장 [R Lab 8.4](보조 사이트) 가정 없는 경계를 손으로 계산하기
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 가상의 취업 지원 사업 자료(참여자 취업률 약 60%, 비참여자 약 50%)를 만든다
#   ② 가정 없는 경계(Manski 경계): ATT와 ATE의 하한·상한을 계산한다
#   ③ 단조 처치선택(MTS)과 단조 처치반응(MTR)을 하나씩 더하며 경계가 어떻게 좁아지는지 본다
#   ④ 부트스트랩으로 경계 양 끝의 표준오차를 구하고 Imbens–Manski 신뢰구간을 계산한다
# 자료: 이 스크립트가 만든 가상 자료(set.seed로 고정).
# 본문에는 코드를 싣지 않았다. 실행 결과는 ch08_rlab_8_4_output.txt와 대조한다.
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
cat("\n[실행 환경]", R.version.string, "\n")
