# [심화 13.2] BLP 회귀와 TOC

> 『계량 인과추론』 제13장 「효과의 이질성과 인과 머신러닝」의 보조 자료입니다. 종이책 본문 13.5.4에서 이 자료를 안내합니다.

무작위 실험에서 BLP는 DR 점수를 이용해 간단히 추정할 수 있다. 학습에 쓰지 않은 표본에서 머신러닝의 예측값 $S_i$와 DR 점수 $\hat\Gamma_i$로 다음 회귀를 추정한다.

$$
\hat\Gamma_i=\beta_1+\beta_2\,(S_i-\bar S)+\varepsilon_i \qquad (웹 13.1)
$$

$\beta_1$은 ATE이고 $\beta_2=\mathrm{Cov}(\tau(X),S)/\mathrm{Var}(S)$다. 원 논문의 기본 추정은 결과 $Y_i$를 가중 회귀하는 방식이고, 식 (웹 13.1)는 R Lab 13.1에서 쓰는 DR 점수 방식의 변형이다. grf의 보정 검정도 같은 목적이지만 별도의 회귀식을 쓰므로 계수의 해석이 똑같지는 않다. $S$의 주효과 등을 넣지 않고 $D$와 $D\times(S-\bar S)$만으로 단순 최소제곱 회귀를 하면, 순수 무작위 실험에서도 $\beta_2$가 일반적으로 정확히 추정되지 않는다(Chernozhukov 외, 2025a). GATES는 $S_i$의 5분위 집단 $G_k$별로 $\hat\Gamma_i$를 평균한 값이다.

TOC는 우선순위 점수의 누적분포를 $F_S$라 할 때 다음과 같다.

$$
\mathrm{TOC}(u)=E\left[\,Y_i(1)-Y_i(0)\mid F_S(S_i)\ge 1-u\,\right]-E\left[\,Y_i(1)-Y_i(0)\,\right]
$$

AUTOC는 $\int_0^1 \mathrm{TOC}(u)\,du$, Qini는 $\int_0^1 u\,\mathrm{TOC}(u)\,du$다(Yadlowsky 외, 2025). 점수가 학습 자료에서 나왔다면 평가는 반드시 다른 자료로 한다.

---
[← 제13장 자료 목록](README.md) · [전체 목록](../README.md)
