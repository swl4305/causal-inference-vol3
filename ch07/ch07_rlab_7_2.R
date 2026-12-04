# ==============================================================================
# 『계량 인과추론』 제7장 [R Lab 7.2] 효과가 0인 약이 사망을 줄여 보이는 이유: 불멸시간 편의
# ------------------------------------------------------------------------------
# 실습 단계
#   ① 가상 코호트 2만 명을 24개월 추적한다. 매달 사망 확률은 1%로 모두 같고,
#      처치(약)는 사망에 아무 영향이 없다(참 효과 = 0, 위험비 = 1).
#   ② 처치는 추적 도중 아무 달에나 시작할 수 있다(살아 있는 사람만 시작).
#   ③ 잘못된 분석: '한 번이라도 처치를 받은 사람'과 '받지 않은 사람'의 24개월 사망 비율 비교
#   ④ 바른 분석: 처치를 시작한 시점부터만 처치군으로 세는 인월(person-month, 한 사람을 한 달 관찰한 기간) 사망률 비교
# 자료: 이 스크립트가 만드는 가상 자료. 패키지는 쓰지 않는다(기본 R).
# 본문에는 코드를 싣지 않았다. 실행하면 본문 상자의 출력이 그대로 나온다
# (ch07_rlab_7_2_output.txt와 대조).
# ==============================================================================

set.seed(2026)
n <- 20000; months <- 24; p_death <- 0.01   # 사람 수, 추적 개월 수, 월 사망 확률

# 각자의 사망 시점(개월): 매달 1% 확률로 사망. 24개월 안에 죽지 않으면 Inf
death_month <- rgeom(n, p_death) + 1
death_month[death_month > months] <- Inf

# 처치 시작 시점: 40%가 1~24개월 중 아무 달에 시작하려 한다(그 전에 죽으면 시작 못 함)
want <- runif(n) < 0.4
start_month <- ifelse(want, sample(1:months, n, replace = TRUE), Inf)
start_month[start_month > death_month] <- Inf      # 시작 달 전에 죽은 사람은 처치를 못 받는다(시작한 달에 죽는 것은 가능)
ever <- is.finite(start_month)

# ③ 잘못된 분석: 시작 시점을 무시하고 '처치를 받은 적이 있는가'로 나눈다
dead <- is.finite(death_month)
risk_ever  <- mean(dead[ever]); risk_never <- mean(dead[!ever])
cat("[잘못된 분석] 24개월 사망 비율  처치 경험 있음:", round(100 * risk_ever, 1), "%",
    " 없음:", round(100 * risk_never, 1), "%  위험비:", round(risk_ever / risk_never, 2), "\n")

# ④ 바른 분석: 처치를 시작하기 전의 기간은 '비처치' 인월로 센다
end_month <- pmin(death_month, months)                         # 마지막 관찰 달
pm_treat   <- ifelse(ever, end_month - start_month + 1, 0)     # 처치 상태로 산 개월 수
pm_untreat <- end_month - pm_treat                             # 처치 전(또는 처치 없이) 산 개월 수
d_treat   <- sum(dead & ever)                                  # 처치 상태에서의 사망(시작 뒤에만 가능)
d_untreat <- sum(dead & !ever)
rate_t <- d_treat / sum(pm_treat); rate_u <- d_untreat / sum(pm_untreat)
cat("[바른 분석] 1,000인월당 사망  처치:", round(1000 * rate_t, 2),
    " 비처치:", round(1000 * rate_u, 2), "  발생률비:", round(rate_t / rate_u, 2), "\n")
cat("[참값] 처치는 사망에 영향이 없다(위험비 = 1). 처치를 시작한 사람은", sum(ever), "명\n")
cat("[실행 환경]", R.version.string, "\n")
