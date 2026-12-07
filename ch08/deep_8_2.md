# [심화 8.2] Imbens–Manski 신뢰구간과 Stoye의 보완

> 『계량 인과추론』 제8장 「민감도 분석과 부분식별」의 보조 자료입니다. 종이책 본문 8.3에서 이 자료를 안내합니다.

**Imbens–Manski 신뢰구간.** 경계의 하한과 상한 추정치를 $\hat{\theta}_l$, $\hat{\theta}_u$, 그 표준오차를 $\hat{\sigma}_l$, $\hat{\sigma}_u$라 하자. Imbens & Manski(2004)는 다음 식을 만족하는 임계값 $c$로 신뢰구간 $[\hat{\theta}_l - c\hat{\sigma}_l,\ \hat{\theta}_u + c\hat{\sigma}_u]$를 만든다.

$$\Phi\!\left(c + \frac{\hat{\theta}_u - \hat{\theta}_l}{\max(\hat{\sigma}_l, \hat{\sigma}_u)}\right) - \Phi(-c) = 1 - \alpha$$

경계의 폭이 표준오차보다 훨씬 크면 첫째 항이 1에 가까워져 $c$는 한쪽 기준값(95%에서 1.645)에 가까워지고, 폭이 0이면 양쪽 기준값(1.96)이 된다. 보조 웹 [\[R Lab 8.1\]](rlab_8_1.md)은 가상 자료로 이 임계값을 계산한다.

**Stoye의 보완.** Stoye(2009)는 이 결과가 참 폭이 0 근처일 때 폭의 추정 오차가 보통의 $\sqrt{n}$ 속도보다 빠르게 줄어든다는 가정(초효율성, superefficiency)에 암묵적으로 의존한다는 점을 밝혔다. 결측 자료의 평균처럼 표본 비율로 경계를 만드는 경우에는 이 가정이 성립하지만, 하한과 상한이 서로 다른 적률 조건에서 오거나 검정 가능한 가정으로 경계를 좁혀 두 끝이 겹칠 수 있는 경우에는 성립하지 않는다. Stoye는 경계의 폭이 매우 작은 경우에도 포함확률이 유지되도록 기존 신뢰구간을 보완했다(Molinari, 2020).

Stoye는 먼저 두 끝의 추정 오차가 따로 움직인다는 점을 반영했다. 두 끝의 표준화한 추정 오차 $(Z_l, Z_u)$가 상관 $\hat{\rho}$인 이변량 표준정규분포를 따른다고 보고, 다음 두 조건을 만족하는 임계값 $(c_l, c_u)$ 가운데 구간의 길이 $\hat{\sigma}_l c_l + \hat{\sigma}_u c_u$를 가장 짧게 하는 값을 고른다(Stoye, 2009의 식 (4)·(5)를 이 책의 기호로 옮김). $\hat{\Delta} = \hat{\theta}_u - \hat{\theta}_l$은 추정한 폭이다.

$$\Pr\!\left(-c_l \le Z_l,\ Z_u \le c_u + \hat{\Delta}/\hat{\sigma}_u\right) \ge 1 - \alpha, \qquad \Pr\!\left(Z_l \le c_l + \hat{\Delta}/\hat{\sigma}_l,\ -c_u \le Z_u\right) \ge 1 - \alpha$$

첫째 조건은 참값이 하한에 있을 때, 둘째 조건은 상한에 있을 때 구간이 참값을 포함할 확률을 $1 - \alpha$ 이상으로 만든다. 신뢰구간은 $[\hat{\theta}_l - c_l\hat{\sigma}_l,\ \hat{\theta}_u + c_u\hat{\sigma}_u]$이다. Imbens–Manski의 식은 두 임계값을 같게 두므로, 두 끝의 표준오차가 같고 두 끝의 오차가 완전히 같이 움직일 때($\hat{\rho} = 1$)에만 두 끝을 정확히 맞춘다.

초효율성 가정에 의존하지 않으려면 위의 두 조건에서 $\hat{\Delta}$ 대신 축소한 폭 $\Delta^{*}$를 쓴다. $\Delta^{*}$는 $\hat{\Delta}$가 미리 정한 문턱 $b_n$보다 크면 $\hat{\Delta}$, 그렇지 않으면 0이다. $b_n$은 표본이 커질수록 0으로 가되 $1/\sqrt{n}$보다는 느리게 줄어드는 수열이다. 이렇게 만든 구간은 초효율성 없이도 포함확률을 지킨다. 다만 상한 추정치가 하한 추정치보다 크게 아래에 있으면 구간이 비게 되는데, Stoye는 이를 ‘상한이 하한보다 작지 않다’는 전제에 대한 검정으로 해석할 수 있다고 보았다.

**R Lab 8.1에서.** 가정 없는 ATE 경계는 폭이 언제나 1이어서 두 끝의 오차가 완전히 같이 움직이고, 두 신뢰구간이 같아진다. 폭이 표본마다 달라지는 MTS 경계(폭 0.593)에서도 폭이 표준오차보다 훨씬 커서 두 방법 모두 1.645를 쓴다. 폭이 표준오차 수준으로 좁다고 가정하면 Stoye의 두 임계값은 서로 달라진다. 이 경우 $\hat{\Delta}$가 문턱보다 훨씬 크므로 $\Delta^{*}$를 써도 결과는 같다.

**참고문헌**

- Imbens, G. W., & Manski, C. F. (2004). Confidence intervals for partially identified parameters. *Econometrica, 72*(6), 1845–1857.
- Molinari, F. (2020). Microeconometrics with partial identification. In S. N. Durlauf, L. P. Hansen, J. J. Heckman, & R. L. Matzkin (Eds.), *Handbook of econometrics* (Vol. 7A, pp. 355–486). Elsevier.
- Stoye, J. (2009). More on confidence intervals for partially identified parameters. *Econometrica, 77*(4), 1299–1315.

---
[← 제8장 자료 목록](README.md) · [전체 목록](../README.md)
