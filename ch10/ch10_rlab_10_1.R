# ==============================================================================
# 『계량 인과추론』 제10장 [R Lab 10.1] rdrobust로 하는 샤프 회귀단절:
#                                       Head Start와 아동 사망
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 자료를 내려받아 배정변수(1960년 군 빈곤율)를 문턱(59.1984) 기준으로 중심화한다
#   ② RD 그림(rdplot)으로 문턱에서 결과가 뛰는지 먼저 본다
#   ③ 배정변수의 밀도가 문턱에서 끊기는지 검정한다(rddensity, 조작 점검)
#   ④ 국소선형 회귀로 효과를 추정한다(rdrobust): MSE 최적 대역폭과 CER 최적 대역폭
#   ⑤ 위약 결과·배정 전 공변량에 같은 추정을 해 설계를 점검한다
#   ⑥ 대역폭을 바꾸어 추정치가 얼마나 흔들리는지 본다
# 자료: Ludwig & Miller(2007)의 미국 군(county) 자료. Cattaneo, Titiunik &
#       Vazquez-Bare(2017)의 재현 저장소(rdpackages-replication/CTV_2017_JPAM)에서
#       공개한 headstart.csv를 내려받는다(공개 자료).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch10_rlab_10_1_output.txt와 대조). rdrobust 판에 따라 소수점 아래가 조금 다를 수 있다.
# ==============================================================================

# ---- 0. 패키지 설치와 불러오기 ----------------------------------------------
pkgs <- c("rdrobust", "rddensity")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages(library(rdrobust))   # RD 그림, 국소다항 추정, 대역폭 선택
suppressPackageStartupMessages(library(rddensity))  # 배정변수 밀도 검정

# ---- 1. 자료 내려받기와 변수 만들기 -----------------------------------------
url <- "https://raw.githubusercontent.com/rdpackages-replication/CTV_2017_JPAM/master/headstart.csv"
if (!file.exists("headstart.csv")) download.file(url, "headstart.csv", mode = "wb")
d <- read.csv("headstart.csv")

cutoff <- 59.1984                              # 1965년 지원 대상 300개 군을 가른 빈곤율
Y  <- d$mort_age59_related_postHS              # 결과: 5–9세 아동의 Head Start 관련 원인 사망률(10만 명당, 1973–83)
R  <- d$povrate60 - cutoff                     # 배정변수: 빈곤율 − 문턱(문턱이 0이 되도록 중심화)
D  <- as.numeric(R >= 0)                       # 처치: 문턱 이상이면 지원 대상(샤프 RD)

cat("[자료] 군의 수:", nrow(d), "| 문턱 이상(지원 대상) 군:", sum(D, na.rm = TRUE),
    "| 결과가 있는 군:", sum(!is.na(Y)), "\n\n")

# ---- 2. RD 그림 ---------------------------------------------------------------
# 문턱 양쪽을 따로 구간(bin)으로 나누어 평균을 점으로 찍고, 4차 다항식 적합선을 겹친다.
# 그림은 '보는 용도'이고, 효과의 추정은 아래 국소선형 회귀로 한다.
png("ch10_rlab_10_1_rdplot.png", width = 1800, height = 1200, res = 300)
ii <- which(!is.na(Y) & Y < 20)                # 원 논문 그림처럼 극단값(20 이상)은 그림에서만 뺀다
rp <- rdplot(Y[ii], R[ii], c = 0, p = 4,
             x.label = "1960년 빈곤율 − 59.1984", y.label = "아동 사망률(10만 명당)",
             title = "", col.dots = "black", col.lines = "#0D6B5E", hide = FALSE)
dev.off()
cat("[RD 그림] 구간 수(왼쪽 | 오른쪽):", rp$J[1], "|", rp$J[2], " → ch10_rlab_10_1_rdplot.png 저장\n\n")

# ---- 3. 밀도 검정(조작 점검) --------------------------------------------------
dens <- rddensity(X = R, c = 0)
cat("[밀도 검정] 문턱에서 배정변수 밀도가 연속인가(rddensity)\n")
cat(sprintf("  대역폭(왼쪽 | 오른쪽): %.2f | %.2f, 유효 관측치: %d | %d, 검정 p값: %.3f\n\n",
            dens$h$left, dens$h$right, dens$N$eff_left, dens$N$eff_right, dens$test$p_jk))

# ---- 4. 국소선형 회귀로 효과 추정 --------------------------------------------
show_rd <- function(fit, label) {
  cat(sprintf("  %-26s 추정치 %7.3f | 강건 95%% CI [%6.3f, %6.3f] | 강건 p = %.3f | h = %5.2f | N = %d | %d\n",
              label, fit$coef[1], fit$ci[3, 1], fit$ci[3, 2], fit$pv[3],
              fit$bws[1, 1], fit$N_h[1], fit$N_h[2]))
}
cat("[효과 추정] 국소선형(p = 1), 삼각 커널, 편의보정 강건 신뢰구간\n")
fit_mse <- rdrobust(Y, R, c = 0, p = 1, bwselect = "mserd")   # 점추정에 최적인 대역폭
fit_cer <- rdrobust(Y, R, c = 0, p = 1, bwselect = "cerrd")   # 신뢰구간 포함오차에 최적인 대역폭
show_rd(fit_mse, "MSE 최적 대역폭")
show_rd(fit_cer, "CER 최적 대역폭")
cat(sprintf("  문턱 바로 왼쪽의 평균 결과(국소선형 절편 추정): %.3f\n\n", fit_mse$beta_Y_p_l[1]))

# ---- 5. 위약 결과와 배정 전 공변량 -------------------------------------------
cat("[위약·균형 점검] 같은 방법(MSE 최적 대역폭, p = 1)으로 문턱에서의 차이를 추정\n")
checks <- list(
  "위약: 같은 연령 손상 사망"       = d$mort_age59_injury_postHS,   # Head Start가 줄일 수 없는 원인
  "위약: 사업 전(1959–64) 관련 사망" = d$mort_age59_related_preHS,   # 사업 이전 시기
  "공변량: 1960년 인구(천 명)"       = d$census1960_pop / 1000,
  "공변량: 1960년 도시 인구 비율"    = d$census1960_pcturban,
  "공변량: 1960년 흑인 인구 비율"    = d$census1960_pctblack,
  "공변량: 1960년 14–17세 취학률"    = d$census1960_pctsch1417
)
for (nm in names(checks)) show_rd(rdrobust(checks[[nm]], R, c = 0, p = 1), nm)
cat("\n")

# ---- 6. 대역폭 민감도 ---------------------------------------------------------
cat("[대역폭 민감도] MSE 최적 대역폭의 0.5–2배에서 추정(편의보정용 대역폭 b도 같은 비율로 바꾼다)\n")
h0 <- fit_mse$bws[1, 1]                        # 추정용 대역폭 h
b0 <- fit_mse$bws[2, 1]                        # 편의보정용 대역폭 b
for (k in c(0.5, 0.75, 1, 1.5, 2)) {
  f <- rdrobust(Y, R, c = 0, p = 1, h = k * h0, b = k * b0)
  show_rd(f, sprintf("h = %.2f × h_MSE", k))
}

cat("\n[실행 환경]", R.version.string, "| rdrobust", as.character(packageVersion("rdrobust")),
    "| rddensity", as.character(packageVersion("rddensity")), "\n")
