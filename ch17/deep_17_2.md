# [심화 17.2] PPI++와 DSL의 추정식

> 『계량 인과추론』 제17장 「AI와 실증연구: AI가 만든 변수, 워크플로·재현성, 논문 쓰기」의 보조 자료입니다. 종이책 본문 17.6.4에서 이 자료를 안내합니다.

회귀계수 $\beta$를 추정한다고 하자. 검증 표본($i = 1, \dots, n$)에는 $(X_i, Y_i, \hat Y_i)$가, 나머지 자료($i = n+1, \dots, n+N$)에는 $(X_i, \hat Y_i)$가 있다. 최소제곱의 정규방정식을 $\sum X_i (Y_i - X_i'\beta) = 0$이라 쓰면, PPI++는 다음 방정식의 해이다.

$$
\frac{\lambda}{N}\sum_{i=n+1}^{n+N} X_i\bigl(\hat Y_i - X_i'\beta\bigr) + \frac{1}{n}\sum_{i=1}^{n} X_i\bigl(Y_i - X_i'\beta\bigr) - \frac{\lambda}{n}\sum_{i=1}^{n} X_i\bigl(\hat Y_i - X_i'\beta\bigr) = 0.
$$

첫째 항은 큰 자료의 AI 측정치로 만든 방정식, 뒤의 두 항은 검증 표본에서 그 방정식의 편의를 추정해 빼는 보정이다. $\lambda = 0$이면 검증 표본만 쓴 최소제곱, $\lambda = 1$이면 PPI이며, PPI++는 추정치의 분산이 가장 작아지는 $\lambda$를 자료로 정한다(Angelopoulos 외, 2026).

DSL은 단위마다 다음과 같이 보정한 결과변수를 만들고, 이를 결과변수로 삼아 선형회귀처럼 이 보정식이 성립하는 분석을 한다. 불확실성을 계산할 때는 보정 단계와 교차적합을 반영한다.

$$
\tilde Y_i = g(\hat Y_i, X_i) + \frac{R_i}{\pi_i}\bigl\{Y_i - g(\hat Y_i, X_i)\bigr\}.
$$

$g(\cdot)$는 AI 측정치와 특징으로 정답을 예측하는 모형(교차적합으로 추정), $R_i$는 단위 $i$가 검증 표본에 뽑혔으면 1인 표시, $\pi_i$는 연구자가 정한 추출 확률이다. $\pi_i$를 알고 있으면 $g(\cdot)$가 틀려도 $\tilde Y_i$의 기댓값이 참값 $Y_i$의 기댓값과 같다. 7장 7.6의 직교 점수와 같은 구조다(Egami 외, 2023).

---
[← 제17장 자료 목록](README.md) · [전체 목록](../README.md)
