# ==============================================================
# 『계량 인과추론』 제16장  R Lab 16.2
# 여덟 학교의 SAT 코칭 실험: 따로, 하나로, 그 사이(부분 풀링)
# --------------------------------------------------------------
# 실습 단계
#  ① Rubin(1981) 표 I의 여덟 학교 추정치와 표준오차를 입력한다.
#  ② metafor로 고정효과(역분산 가중), 랜덤효과(REML, DerSimonian-Laird)
#     메타분석을 하고 tau, I^2, 신뢰구간, 예측구간을 비교한다.
#  ③ bayesmeta로 위계 베이즈 모형(평균에 평평한 사전분포, tau에 균등 사전분포)을
#     추정해 학교별 수축 추정치, 새 학교의 예측분포, A학교 효과가 28점 이상일 확률을 계산한다.
# 자료: Rubin(1981, Journal of Educational Statistics 6(4)) 표 I의 공개된 요약 통계.
# 본문에는 코드를 싣지 않았다. 실행하면 ch16_rlab_16_2_output.txt와 같은 출력이
# 나온다(보조 웹 R Lab 16.2 페이지에는 그 일부를 실었다).
# ==============================================================

# ---- 0. 패키지 준비 ------------------------------------------------
for (p in c("metafor", "bayesmeta")) {                         # 필요한 패키지 목록
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p) # 없으면 설치
}
suppressPackageStartupMessages(library(metafor))     # 고전적 메타분석
suppressPackageStartupMessages(library(bayesmeta))   # 위계 베이즈 메타분석

# ---- ① 자료: 여덟 학교의 효과 추정치(점수)와 표준오차 -----------------
schools <- data.frame(
  school = LETTERS[1:8],                                           # 학교 A–H
  y  = c(28.39, 7.94, -2.75, 6.82, -0.64, 0.63, 18.01, 12.16),     # 학교별 코칭 효과 추정치(SAT 언어 점수)
  se = c(14.9, 10.2, 16.3, 11.0, 9.4, 11.4, 10.4, 17.6)            # 각 추정치의 표준오차
)
cat("== ① 자료(Rubin, 1981, 표 I) ==\n")
print(schools, row.names = FALSE)

# ---- ② 고정효과와 랜덤효과 메타분석 ---------------------------------
fe   <- rma(yi = y, sei = se, data = schools, method = "FE")     # 고정효과: 모든 학교의 참 효과가 같다고 가정
reml <- rma(yi = y, sei = se, data = schools, method = "REML")   # 랜덤효과: 참 효과가 학교마다 다르다고 허용(REML)
dl   <- rma(yi = y, sei = se, data = schools, method = "DL")     # 랜덤효과: DerSimonian-Laird 추정
pr   <- predict(reml)                                            # REML 모형의 예측구간(새 학교의 참 효과 범위)
cat("\n== ② 고전적 메타분석 ==\n")
cat(sprintf("고정효과 평균 %.2f (SE %.2f, 95%% CI %.2f ~ %.2f)\n", fe$b, fe$se, fe$ci.lb, fe$ci.ub))
cat(sprintf("Cochran Q = %.2f (자유도 7, p = %.2f), I^2 = %.1f%%\n", fe$QE, fe$QEp, fe$I2))
cat(sprintf("REML: tau = %.2f, 평균 %.2f (95%% CI %.2f ~ %.2f), 95%% 예측구간 %.2f ~ %.2f\n",
            sqrt(reml$tau2), reml$b, reml$ci.lb, reml$ci.ub, pr$pi.lb, pr$pi.ub))
cat(sprintf("DL:   tau = %.2f, 평균 %.2f\n", sqrt(dl$tau2), dl$b))

# ---- ③ 위계 베이즈와 부분 풀링 -------------------------------------
bm <- bayesmeta(y = schools$y, sigma = schools$se, labels = schools$school,
                # 평균 효과 mu: 사전분포를 지정하지 않으면 평평한(정보 없는) 사전분포를 쓴다
                tau.prior = "uniform")                    # 학교 간 표준편차 tau: 균등 사전분포(Rubin과 같은 선택)
cat("\n== ③ 위계 베이즈(bayesmeta) ==\n")
cat(sprintf("tau 사후 중앙값 %.1f, 95%% 분위수(한쪽 95%% 상한) %.1f\n",
            bm$qposterior(tau.p = 0.5), bm$qposterior(tau.p = 0.95)))
cat(sprintf("평균 효과 mu: 사후평균 %.1f, 95%% 신용구간 %.1f ~ %.1f\n",
            bm$summary["mean", "mu"], bm$summary["95% lower", "mu"], bm$summary["95% upper", "mu"]))
cat(sprintf("새 학교의 효과(예측분포) 95%% 구간 %.1f ~ %.1f\n",
            bm$summary["95% lower", "theta"], bm$summary["95% upper", "theta"]))
shr <- bm$theta                                            # 학교별 사후 요약(수축 추정치)
out <- data.frame(학교 = schools$school, 따로 = schools$y,
                  부분풀링 = round(shr["mean", ], 1),
                  하한 = round(shr["95% lower", ], 1), 상한 = round(shr["95% upper", ], 1))
print(out, row.names = FALSE)

# A학교 효과가 28점 이상일 사후확률: bayesmeta의 학교별 사후분포 함수로 계산한다
pA <- 1 - bm$pposterior(theta = 28, individual = "A")       # 위계 베이즈: P(A학교 참 효과 >= 28 | 자료)
pA_sep <- 1 - pnorm(28, schools$y[1], schools$se[1])         # A학교 자료만 따로 쓸 때(정규근사)
cat(sprintf("P(A학교 참 효과 >= 28 | 자료): 위계 베이즈 %.3f; A학교만 따로 쓴 정규근사 %.3f\n", pA, pA_sep))

# 그림 16-2용 자료 저장(그림 코드는 원고 code 폴더에만 둔다)
write.csv(out, "ch16_rlab_16_2_shrink.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\n그림용 자료 저장: ch16_rlab_16_2_shrink.csv\n")
cat(sprintf("\n실행 환경: %s, metafor %s, bayesmeta %s\n", R.version.string,
            packageVersion("metafor"), packageVersion("bayesmeta")))
