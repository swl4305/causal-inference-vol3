# =====================================================================
# 『계량 인과추론』 제6장 R Lab 6.2
# 제목: 배제 제약을 바꾸면 Heckman 보정은 얼마나 흔들리는가
#
# 실습 단계
#   ① 기혼 여성 753명의 자료(Mroz, 1987)에서, 일하는 여성 428명만으로
#      임금식을 OLS로 추정하고 기본 가정을 점검한다(VIF, Breusch–Pagan, 강건 표준오차).
#   ② Heckman 2단계 추정(프로빗 → 역밀스비 → 임금식)을 배제 제약을 바꾸어 세 번 한다.
#      (가) 본인의 근로소득을 제외한 가구소득·나이·자녀 수를 선택식에만 넣는 경우
#      (나) 자녀 수만 선택식에만 넣는 경우
#      (다) 배제 제약 없이 선택식과 임금식에 같은 변수를 넣는 경우
#   ③ 역밀스비가 임금식 설명변수와 얼마나 겹치는지(R², VIF)를 계산하고,
#      부트스트랩 표준오차로 추정치가 얼마나 불안정한지 비교한다.
#
# 자료: AER 패키지의 PSID1976(Mroz, 1987 자료; 1975년 기준 753명, 428명 취업).
# 이 책의 기호: 참여(선택) 여부 = 일하는지 여부, 결과 = 시간당 임금의 로그.
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch06_rlab_6_2_output.txt와 대조).
# =====================================================================

# ---- 0. 패키지 설치와 불러오기 ------------------------------------------
pkgs <- c("AER", "car", "lmtest", "sandwich")          # 필요한 패키지 목록
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")  # 없으면 설치
}
suppressPackageStartupMessages({
  library(AER)       # PSID1976 자료가 들어 있다
  library(car)       # vif(): 다중공선성 진단
  library(lmtest)    # bptest(): 이분산 검정, coeftest(): 강건 표준오차 표
  library(sandwich)  # vcovHC(): 이분산에 강건한 분산 추정
})

# ---- 1. 자료 준비 --------------------------------------------------------
data("PSID1976", package = "AER")                       # 기혼 여성 753명
d <- PSID1976
d$work    <- as.numeric(d$participation == "yes")       # 1이면 1975년에 일함
d$lwage   <- ifelse(d$work == 1, log(d$wage), NA)       # 일한 사람만 임금이 관찰됨
d$exper   <- d$experience                               # 노동시장 경력(년)
d$expersq <- d$experience^2                             # 경력의 제곱
d$educ    <- d$education                                # 교육 연수
d$nwinc   <- (d$fincome - d$hours * d$wage) / 1000      # 아내 소득을 뺀 가구소득(천 달러)
cat("표본:", nrow(d), "명, 취업:", sum(d$work), "명\n\n")

# ---- 2. ① 일하는 여성만으로 추정한 OLS와 기본 가정 점검 -----------------------
ols <- lm(lwage ~ educ + exper + expersq, data = d, subset = work == 1)
cat("[OLS] 교육 계수(강건 표준오차):\n")
print(round(coeftest(ols, vcov = vcovHC(ols, type = "HC1"))["educ", 1:2], 4))
cat("VIF(경력과 경력 제곱은 함께 들어가므로 높게 나온다):\n")
print(round(vif(ols), 2))
cat("Breusch–Pagan 검정 p값:", round(bptest(ols)$p.value, 3), "\n\n")

# ---- 3. ② Heckman 2단계 추정 함수 ----------------------------------------
# 1단계: 전체 753명으로 일할 확률의 프로빗을 추정한다.
# 2단계: 프로빗 지수로 역밀스비(lambda)를 계산해, 일하는 사람의 임금식에 더한다.
heckit2 <- function(sel_formula, data) {
  pr  <- glm(sel_formula, family = binomial(link = "probit"), data = data)
  idx <- predict(pr, type = "link")                    # 프로빗 지수 z'gamma
  data$lambda <- dnorm(idx) / pnorm(idx)                # 역밀스비
  out <- lm(lwage ~ educ + exper + expersq + lambda, data = data, subset = work == 1)
  # 역밀스비가 임금식 설명변수로 얼마나 설명되는지(공선성 진단)
  r2  <- summary(lm(lambda ~ educ + exper + expersq, data = data,
                    subset = work == 1))$r.squared
  c(educ = unname(coef(out)["educ"]), lambda = unname(coef(out)["lambda"]),
    r2_lambda = r2, vif_lambda = 1 / (1 - r2))
}

# 배제 제약을 바꾼 세 가지 선택식
sel_a <- work ~ educ + exper + expersq + nwinc + age + youngkids + oldkids  # (가)
sel_b <- work ~ educ + exper + expersq + youngkids + oldkids                # (나)
sel_c <- work ~ educ + exper + expersq                                      # (다) 배제 제약 없음

# ---- 4. ③ 부트스트랩 표준오차 ---------------------------------------------
# 2단계 추정의 보통 표준오차는 역밀스비가 추정값이라는 점을 반영하지 못하므로
# 사람을 복원추출해 전체 절차를 500번 반복한다.
boot_se <- function(sel_formula, data, B = 500) {
  res <- replicate(B, {
    i <- sample.int(nrow(data), replace = TRUE)
    heckit2(sel_formula, data[i, ])[c("educ", "lambda")]
  })
  apply(res, 1, sd)
}
set.seed(20261031)                                      # 결과 고정
models <- list("(가)" = sel_a,   # 본인 근로소득 제외 가구소득·나이·자녀 수를 배제
               "(나)" = sel_b,   # 자녀 수만 배제
               "(다)" = sel_c)   # 배제 제약 없음
tab <- t(sapply(models, function(f) {
  est <- heckit2(f, d); se <- boot_se(f, d)
  c(educ = est["educ"], se_educ = se["educ"],
    lambda = est["lambda"], se_lambda = se["lambda"],
    R2_lambda = est["r2_lambda"], VIF_lambda = est["vif_lambda"])
}))
colnames(tab) <- c("교육계수", "교육SE", "람다계수", "람다SE", "람다R2", "람다VIF")
ols_row <- c(unname(coef(ols)["educ"]), sqrt(vcovHC(ols, type = "HC1")["educ", "educ"]),
             NA, NA, NA, NA)
tab <- rbind("OLS" = ols_row, tab)   # OLS는 일하는 여성만
cat("[Heckman 2단계: 배제 제약에 따른 비교] SE는 OLS는 강건, 나머지는 부트스트랩(500회)\n")
print(as.data.frame(round(tab, 3)))

# 실행 환경 기록
cat("\nR ", R.version$major, ".", R.version$minor,
    " / AER ", as.character(packageVersion("AER")), "\n", sep = "")
