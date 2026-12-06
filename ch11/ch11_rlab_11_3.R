# =====================================================================
# 『계량 인과추론』 제11장 [R Lab 11.3]
# 참값을 아는 시차 도입 자료: 이원고정효과 회귀와 새 추정량 비교하기
#
# 실습 단계
#   ① 가상의 시·군 60곳에 한 정책이 세 차례(2014·2017·2020년)에 나뉘어
#      도입되는 자료를 만든다. 효과는 도입 뒤 해마다 커지고, 먼저 도입한
#      코호트일수록 더 빨리 커진다. 참값을 알고 있으므로 추정치와 견줄 수 있다.
#   ② 이원고정효과(TWFE) 회귀의 계수를 구하고, Goodman-Bacon 분해로
#      그 계수가 어떤 2×2 비교들의 가중평균인지 나누어 본다.
#   ③ 이질성에 강건한 추정량 네 가지(Callaway–Sant'Anna, Sun–Abraham,
#      Borusyak–Jaravel–Spiess 대체 추정, Gardner 2단계)로 같은 효과를 추정하고,
#      사건연구(상대시점별 효과)를 TWFE 사건연구·참값과 비교한다.
#
# 자료: 이 스크립트가 만드는 가상 자료다(set.seed로 고정).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch11_rlab_11_3_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 준비 ----
pkgs <- c("fixest", "bacondecomp", "did", "didimputation", "did2s")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(fixest)          # 고정효과 회귀, sunab() 사건연구
  library(bacondecomp)     # Goodman-Bacon 분해
  library(did)             # Callaway–Sant'Anna 집단-시점 ATT
  library(didimputation)   # Borusyak–Jaravel–Spiess 대체 추정
  library(did2s)           # Gardner 2단계 이중차분
})
f3 <- function(x) formatC(x, format = "f", digits = 3)

# ---- ① 가상 자료 만들기 ----
set.seed(20261103)
years  <- 2010:2021
cohort <- c(rep(2014, 15), rep(2017, 15), rep(2020, 15), rep(0, 15))  # 0 = 끝내 도입하지 않음
slope  <- c("2014" = 0.6, "2017" = 0.4, "2020" = 0.2)               # 코호트별 효과가 커지는 속도
n      <- length(cohort)
alpha  <- rnorm(n, 0, 1)                                  # 시·군마다 다른 고정된 수준
lambda <- 0.1 * (years - 2010) + rnorm(length(years), 0, 0.2)   # 모든 시·군에 공통인 연도 충격

dat <- expand.grid(id = 1:n, year = years)
dat$g    <- cohort[dat$id]                                    # 도입 연도(코호트)
dat$D    <- as.integer(dat$g > 0 & dat$year >= dat$g)         # 실제로 처치를 받는가(흡수 처치)
dat$rel  <- ifelse(dat$g > 0, dat$year - dat$g, NA)           # 도입 후 경과 연수(사건시간)
dat$tau  <- ifelse(dat$D == 1, slope[as.character(dat$g)] * (dat$rel + 1), 0)   # 참 효과
dat$y    <- alpha[dat$id] + lambda[dat$year - 2009] + dat$tau + rnorm(nrow(dat), 0, 0.3)
dat      <- dat[order(dat$id, dat$year), ]

cat("[자료] 시·군", n, "곳 × 연도", length(years), "개 =", nrow(dat), "관측치\n")
cat("  코호트(도입 연도): 2014년 15곳 | 2017년 15곳 | 2020년 15곳 | 끝내 도입하지 않음 15곳\n")
true_att <- mean(dat$tau[dat$D == 1])
cat("  참값: 처치받은 시·군-연도의 평균 효과(ATT) =", f3(true_att),
    "| 처치받은 관측치", sum(dat$D), "개\n\n")

# ---- ② TWFE 회귀와 Goodman-Bacon 분해 ----
twfe <- feols(y ~ D | id + year, data = dat, cluster = ~ id)
cat("[TWFE] y ~ D | 시·군 + 연도 고정효과, 시·군 군집 표준오차(군집 60개)\n")
cat("  계수", f3(coef(twfe)["D"]), "| SE", f3(se(twfe)["D"]),
    "| 95% CI [", f3(confint(twfe)["D", 1]), ",", f3(confint(twfe)["D", 2]), "]\n\n")

bd <- bacon(y ~ D, data = dat, id_var = "id", time_var = "year", quietly = TRUE)
cat("[Goodman-Bacon 분해] TWFE 계수 = 2×2 비교들의 가중평균\n")
lab <- c("Treated vs Untreated"     = "처치 vs 끝내 미처치      ",
         "Earlier vs Later Treated" = "먼저 처치 vs 아직 미처치 ",
         "Later vs Earlier Treated" = "나중 처치 vs 이미 처치   ")
for (ty in names(lab)) {
  s <- bd[bd$type == ty, ]
  cat(sprintf("  %s 가중치 합 %s | 가중 평균 추정치 %s | 비교 %d개(음수 %d개)\n",
              lab[ty], f3(sum(s$weight)), f3(sum(s$weight * s$estimate) / sum(s$weight)),
              nrow(s), sum(s$estimate < 0)))
}
cat("  가중합(= TWFE 계수):", f3(sum(bd$weight * bd$estimate)), "\n\n")

# ---- ③ 이질성에 강건한 추정량 ----
set.seed(1)   # did 패키지의 승수 부트스트랩 표준오차를 고정
cs_nt <- att_gt(yname = "y", tname = "year", idname = "id", gname = "g",
                data = dat, control_group = "nevertreated", base_period = "universal",
                print_details = FALSE)
cs_ny <- att_gt(yname = "y", tname = "year", idname = "id", gname = "g",
                data = dat, control_group = "notyettreated", base_period = "universal",
                print_details = FALSE)
a_nt <- aggte(cs_nt, type = "simple")
a_ny <- aggte(cs_ny, type = "simple")

dat$g_sa <- ifelse(dat$g == 0, 10000, dat$g)          # sunab()에서 끝내 미처치 = 먼 미래
sa  <- feols(y ~ sunab(g_sa, year) | id + year, data = dat, cluster = ~ id)
sa_att <- aggregate(sa, agg = "ATT")

bjs <- did_imputation(data = dat, yname = "y", gname = "g", tname = "year", idname = "id")
g2  <- did2s(dat, yname = "y", first_stage = ~ 0 | id + year,
             second_stage = ~ i(D, ref = FALSE), treatment = "D", cluster_var = "id",
             verbose = FALSE)

cat("[전체 ATT 비교] 참값", f3(true_att), "\n")
row <- function(nm, est) cat(sprintf("  %s 추정치 %s | 참값과의 차이 %s\n", nm, f3(est), f3(est - true_att)))
row("(1) TWFE                         ", coef(twfe)["D"])
row("(2) CS, 끝내 미처치 비교           ", a_nt$overall.att)
row("(3) CS, 아직 미처치 비교           ", a_ny$overall.att)
row("(4) Sun-Abraham(끝내 미처치 비교)  ", sa_att[1, 1])
row("(5) BJS 대체 추정                  ", bjs$estimate[1])
row("(6) Gardner 2단계                  ", coef(g2)[1])
cat("  표준오차: (1)", f3(se(twfe)["D"]), "| (2)", f3(a_nt$overall.se), "| (3)", f3(a_ny$overall.se),
    "| (4)", f3(sa_att[1, 2]), "| (5)", f3(bjs$std.error[1]), "| (6)", f3(se(g2)[1]), "\n")
cat("  (표준오차는 패키지마다 계산 방식이 달라 크기를 직접 비교하지 않는다)\n\n")

# ---- 사건연구: 상대시점별 효과 ----
dat$rel_tw <- ifelse(is.na(dat$rel), -1000, dat$rel)   # 끝내 미처치는 기준 범주
es_tw <- feols(y ~ i(rel_tw, ref = c(-1, -1000)) | id + year, data = dat, cluster = ~ id)
es_cs <- aggte(cs_nt, type = "dynamic")
tw <- coef(es_tw); names(tw) <- sub("rel_tw::", "", names(tw))

# 참값: 상대시점 e에 관측되는 코호트들의 효과를 시·군 수로 평균
true_e <- tapply(dat$tau[dat$D == 1], dat$rel[dat$D == 1], mean)

cat("[사건연구] 상대시점 e(도입 연도 = 0)별 효과: 참값 | TWFE 사건연구 | CS(끝내 미처치)\n")
for (e in -4:7) {
  tv <- if (e >= 0) true_e[as.character(e)] else 0
  te <- if (e == -1) 0 else tw[as.character(e)]
  ce <- es_cs$att.egt[es_cs$egt == e]
  cat(sprintf("  e = %2d: %s | %s | %s\n", e, f3(tv), f3(te), f3(ce)))
}
cat("  (e = -1은 기준 시점. TWFE 사건연구의 e = -1 값은 0으로 정규화된 것이다)\n\n")

# 그림용 자료 저장(본문 그림 11-4)
out <- data.frame(e = -4:7,
                  true = sapply(-4:7, function(e) if (e >= 0) true_e[as.character(e)] else 0),
                  twfe = sapply(-4:7, function(e) if (e == -1) 0 else tw[as.character(e)]),
                  cs   = sapply(-4:7, function(e) es_cs$att.egt[es_cs$egt == e]),
                  cs_se = sapply(-4:7, function(e) es_cs$se.egt[es_cs$egt == e]))
write.csv(out, "ch11_rlab_11_3_eventstudy.csv", row.names = FALSE)

cat("실행 환경:", R.version.string, "| fixest", as.character(packageVersion("fixest")),
    "| bacondecomp", as.character(packageVersion("bacondecomp")),
    "| did", as.character(packageVersion("did")),
    "| didimputation", as.character(packageVersion("didimputation")),
    "| did2s", as.character(packageVersion("did2s")), "\n")
