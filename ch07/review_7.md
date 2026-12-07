# 제7장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제7장 「관찰가능 변수에 의한 선택」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 7장’에서 이 자료를 안내합니다.

## 복습 문제

1. 비교란성과 공통 분포범위 조건을 각각 한 문장으로 설명하라. ATT만 추정한다면 두 조건은 어떻게 약해지는가?
2. [R Lab 7.1](rlab_7_1.md)에서 단순 비교는 −635달러로 부호까지 틀렸지만, 공변량을 조정한 네 추정치는 모두 양(+)이었다. 이 차이를 6장의 선택편의 세 요소($B_1$, $B_2$, $B_3$)로 설명하라.
3. 여는 사례의 모형 설정 검정은 무엇을 점검하고 무엇을 점검하지 못하는가? 회귀와 성향점수 매칭의 추정치가 크게 달랐던 이유로 무엇을 들 수 있는가?
4. 성향점수 모형을 평가할 때 예측력이 아니라 균형을 기준으로 삼는 이유는 무엇인가? 공변량마다 $t$-검정을 하는 대신 표준화 평균차이를 쓰는 이유는 무엇인가?
5. [R Lab 7.1](rlab_7_1.md)에서 매칭 추정치는 실험 기준치에 가장 가까웠다. 그런데도 이 추정치를 ‘NSW 참여자의 효과’로 보고하면 안 되는 이유는 무엇인가?
6. ATT 역확률 가중에서 성향점수가 0.95인 비교 집단 사람의 무게는 얼마인가? 이런 무게가 많을 때 쓸 수 있는 대응 방법 세 가지와 각 방법이 추정대상에 미치는 영향을 설명하라.
7. 이중강건 추정이 ‘두 번 안전하다’는 말은 어떤 조건에서 맞고 어떤 조건에서 틀리는가?
8. 한 연구가 2018~2022년 건강보험 자료에서 ‘연구 기간에 한 번이라도 약을 처방받은 사람’과 ‘처방받지 않은 사람’의 사망률을 비교했다. 이 설계의 문제를 불멸시간 편의로 설명하고, 표적시험 모방으로 다시 설계하라.

## 더 읽을거리

- Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the propensity score in observational studies for causal effects. *Biometrika, 70*(1), 41–55. 성향점수와 강한 무시가능성의 원전이다. 1~2절의 정의와 정리를 읽어 보라.
- Imbens, G. W. (2004). Nonparametric estimation of average treatment effects under exogeneity: A review. *The Review of Economics and Statistics, 86*(1), 4–29. 이 장의 가정과 추정 방법을 경제학의 언어로 정리한 리뷰이다.
- Austin, P. C. (2011). An introduction to propensity score methods for reducing the effects of confounding in observational studies. *Multivariate Behavioral Research, 46*(3), 399–424. 매칭·층화·가중과 균형 진단을 실무자 눈높이에 맞춰 설명한다.
- Hernán, M. A., & Robins, J. M. (2016). Using big data to emulate a target trial when a randomized trial is not available. *American Journal of Epidemiology, 183*(8), 758–764. 표적시험 모방의 계획서 요소를 호르몬대체요법의 예로 보여 준다.
- Imbens, G. W., & Xu, Y. (2025). Comparing experimental and nonexperimental methods: What lessons have we learned four decades after LaLonde (1986)? *Journal of Economic Perspectives, 39*(4), 173–202. 공통 분포범위, 추정 방법, 위약 검정의 역할을 LaLonde 자료로 다시 확인한다.

---
[← 제7장 자료 목록](README.md) · [전체 목록](../README.md)
