# ==============================================================================
# 『계량 인과추론』 제8장 [R Lab 8.3] 누락변수는 얼마나 강해야 결론을 뒤집는가:
#                                     다르푸르 폭력 노출과 평화 태도
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 회귀분석: 폭력 피해(directlyharmed)가 평화 태도 지수(peacefactor)에 미친 효과를
#      마을 고정효과와 공변량을 통제해 추정하고, 기본 가정(VIF, Breusch–Pagan, 강건 표준오차)을 점검
#   ② 편R² 민감도 분석: 처치의 편R², 강건성 값(RV, RV_α)을 계산
#   ③ 정식 벤치마킹: '여성(female)' 변수의 1배·2배·3배만큼 강한 교란이 있을 때의 조정 추정치
#   ④ 등고선 그림(점추정치·t값)을 PNG 파일로 저장
# 자료: sensemakr 패키지에 들어 있는 darfur 자료(Cinelli & Hazlett, 2020의 실행 예).
#       공개 자료이며 다르푸르 주민 설문(Darfurian Voices)에서 나왔다.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch08_rlab_8_3_output.txt와 대조).
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------------------
pkgs <- c("sensemakr", "sandwich", "lmtest", "car")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(sensemakr))  # 편R² 민감도 분석
suppressPackageStartupMessages(library(sandwich))   # 강건 표준오차
suppressPackageStartupMessages(library(lmtest))     # coeftest(), bptest()
suppressPackageStartupMessages(library(car))        # vif()

data("darfur", package = "sensemakr")   # 자료 불러오기
cat("표본:", nrow(darfur), "명 | 마을:", length(unique(darfur$village)), "곳\n")

# ---- 1. 회귀분석 -------------------------------------------------------------
# 결과: 평화 태도 지수(0~1), 처치: 공격으로 직접 다치거나 불구가 되었는지(0/1)
# 통제: 여성, 나이, 농부·목축인 여부, 과거 투표, 가구원 수, 마을 고정효과
fit <- lm(peacefactor ~ directlyharmed + age + farmer_dar + herder_dar +
            pastvoted + hhsize_darfur + female + village, data = darfur)
b  <- coef(summary(fit))["directlyharmed", ]                       # 일반 표준오차
# 같은 마을 주민은 비슷한 일을 겪었으므로 마을 단위 군집 강건 표준오차도 함께 본다
rb <- coeftest(fit, vcov = vcovCL(fit, cluster = ~village))["directlyharmed", ]
cat("\n[회귀] directlyharmed 계수:", round(b[1], 3),
    "| 표준오차:", round(b[2], 3), "| t:", round(b[3], 2),
    "| 마을 군집 강건 표준오차:", round(rb[2], 3), "| 자유도:", fit$df.residual, "\n")

# 기본 가정 점검
# VIF와 Breusch–Pagan 검정은 마을 고정효과(더미 485개)를 뺀 모형에서 계산한다.
# 고정효과를 넣은 모형에서는 주민이 한 명뿐인 마을이 많아 두 진단이 의미를 잃는다.
fit_nov <- lm(peacefactor ~ directlyharmed + age + farmer_dar + herder_dar +
                pastvoted + hhsize_darfur + female, data = darfur)
cat("[회귀 진단] VIF 최댓값(마을 고정효과 제외 모형):", round(max(vif(fit_nov)), 2),
    "| Breusch–Pagan p값(같은 모형):", signif(bptest(fit_nov)$p.value, 3), "\n")

# ---- 2. 편R² 민감도 분석과 3. 정식 벤치마킹 -----------------------------------
sens <- sensemakr(model = fit, treatment = "directlyharmed",
                  benchmark_covariates = "female",   # 비교 기준 공변량
                  kd = 1:3,                          # 처치 쪽 강도: 여성의 1, 2, 3배
                  ky = 1:3,                          # 결과 쪽 강도: 여성의 1, 2, 3배
                  q = 1, alpha = 0.05)               # 효과를 0으로 만드는 경우, 5% 수준
st <- sens$sensitivity_stats
cat("\n[민감도 통계] 처치의 편R²(R2_YD|X):", sprintf("%.1f%%", 100 * st$r2yd.x),
    "| RV:", sprintf("%.1f%%", 100 * st$rv_q),
    "| RV_alpha:", sprintf("%.1f%%", 100 * st$rv_qa), "\n")

bd <- sens$bounds
cat("\n[벤치마킹] 여성(female)의 k배만큼 강한 교란을 가정할 때\n")
cat(sprintf("  %-10s %8s %8s %10s %8s %18s\n",
            "기준", "R2_DZ|X", "R2_YZ|DX", "조정 추정치", "조정 t", "조정 95% 신뢰구간"))
for (i in seq_len(nrow(bd))) {
  cat(sprintf("  %-10s %7.1f%% %7.1f%% %10.3f %8.2f    [%6.3f, %6.3f]\n",
              bd$bound_label[i], 100 * bd$r2dz.x[i], 100 * bd$r2yz.dx[i],
              bd$adjusted_estimate[i], bd$adjusted_t[i],
              bd$adjusted_lower_CI[i], bd$adjusted_upper_CI[i]))
}

# ---- 4. 등고선 그림 저장 ------------------------------------------------------
png("ch08_rlab_8_3_contour.png", width = 1600, height = 800, res = 200)
par(mfrow = c(1, 2))
plot(sens, sensitivity.of = "estimate")   # 조정 점추정치 등고선
plot(sens, sensitivity.of = "t-value")    # 조정 t값 등고선
dev.off()
cat("\n[그림] ch08_rlab_8_3_contour.png 저장\n")

cat("\n[실행 환경]", R.version.string, "| sensemakr", as.character(packageVersion("sensemakr")),
    "| sandwich", as.character(packageVersion("sandwich")),
    "| lmtest", as.character(packageVersion("lmtest")), "\n")
