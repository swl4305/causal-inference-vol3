# 제15장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제15장 「처치효과에서 정책효과로: 한계처치효과와 충분통계량」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리, 이 장의 보조 자료: 보조 웹 15장’에서 이 자료를 안내합니다.

## 복습 문제

1. 여는 사례에서 도구변수 추정치(0.0951)와 비례 확대 정책의 MPRTE(0.0148)가 크게 다른 이유를 ‘누구의 평균인가’라는 관점에서 설명하라.
2. 식 (15.1)의 선택 규칙에서 참여 확률이 $P(Z) = 0.2$에서 0.5로 오를 때 새로 참여하는 사람은 누구인가? $\text{MTE}(u) = 40 - 50u$라면 이 변화의 LATE는 얼마인가?
3. Vytlacil(2002)의 동치 결과가 ‘MTE를 쓰면 LATE보다 강한 가정이 필요하다’는 주장에 대해 무엇을 말해 주는지, 그리고 새로운 가정이 실제로 필요해지는 지점은 어디인지 설명하라.
4. 이득에 따른 선택이 있는 경우와 [사례 15.1]처럼 이득에 대한 역선택이 있는 경우, 참여율을 높이는 정책의 PRTE는 현재 참여자의 평균 효과(ATT)와 비교해 각각 어느 쪽으로 다를 것으로 예상되는가? 그 예상이 정책이 누구를 움직이는지에 따라 달라질 수 있음을 [R Lab 15.1](rlab_15_1.md)의 정책 A·B로 설명하라.
5. [R Lab 15.1](rlab_15_1.md)에서 정책 A와 정책 B의 PRTE가 부호까지 다른 이유를 그림 15-2의 가중치로 설명하고, 정책 B의 추정치가 더 불확실한 이유를 공통 분포범위와 연결해 쓰라.
6. Mogstad 외(2018)의 모기장 연구에서 함수 형태 제약을 풀자 경계가 넓어진 결과를 ‘가정의 강도와 결론의 정밀성 사이 관계’로 설명하라. 경계가 넓어도 정책 결정에 쓸 수 있는 경우는 언제인가?
7. Harberger 공식 $dW/dt = t \cdot dx/dt$에서 수요와 공급의 기울기를 따로 알 필요가 없는 이유를 축약형 효과 $dx/dt$의 역할과 포락선 정리를 함께 이용해 설명하라.
8. Hendren(2016)의 직업훈련 계산에서 MVPF가 1.85와 1.52로 달라진 이유를 쓰고, 한국의 직업훈련 사업에 MVPF를 적용할 때 지불의사를 어떻게 정할지 제안하라.

## 더 읽을거리

- Heckman, J. J., & Vytlacil, E. (2005). Structural equations, treatment effects, and econometric policy evaluation. *Econometrica, 73*(3), 669–738. MTE로 처치효과 문헌과 구조적 정책평가를 잇는 원전이다. 가중치와 정책관련 처치효과의 정의가 모두 여기에 있다.
- Cornelissen, T., Dustmann, C., Raute, A., & Schönberg, U. (2016). From LATE to MTE: Alternative methods for the evaluation of policy interventions. *Labour Economics, 41*, 47–60. 응용 연구자를 위한 MTE 입문으로, 추정 절차와 가정을 단계별로 설명한다.
- Mogstad, M., & Torgovitsky, A. (2018). Identification and extrapolation of causal effects with instrumental variables. *Annual Review of Economics, 10*, 577–613. 도구변수에서 정책관련 모수로 외삽하는 방법들을 부분식별의 틀로 묶어 정리한다.
- Finkelstein, A., & Hendren, N. (2020). Welfare analysis meets causal inference. *Journal of Economic Perspectives, 34*(4), 146–167. 인과추정치로 MVPF를 계산하는 방법과 어떤 인과효과가 후생 분석에 필요한지를 쉬운 말로 설명한다.
- Kleven, H. J. (2021). Sufficient statistics revisited. *Annual Review of Economics, 13*, 515–538. 충분통계량 접근의 세 가정과 그 일반화를 비판적으로 검토한다.

---
[← 제15장 자료 목록](README.md) · [전체 목록](../README.md)
