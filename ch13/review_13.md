# 제13장 복습 문제와 더 읽을거리

> 『계량 인과추론』 제13장 「효과의 이질성과 인과 머신러닝」의 보조 자료입니다. 종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 13장’에서 이 자료를 안내합니다.

## 복습 문제

1. ATE의 정의는 동질적 효과를 가정하지 않는데, 식 (13.1)의 회귀계수로 효과를 추정할 때는 왜 동질성이 문제가 되는가? 13.1.1의 세 가지 문제를 들고, 13.1.5를 참고해 머신러닝이 이 가운데 무엇을 돕고 무엇을 돕지 못하는지 설명하라.
2. CATE와 개인 처치효과(ITE)의 차이를 설명하고, 추정 CATE의 특성별 차이가 작아도 개인 효과가 모두 같다고 말할 수 없는 이유를 쓰라.
3. 처치 후에 측정한 변수를 조절변수로 쓰면 어떤 문제가 생기는가? 13.2.3의 정의를 이용해 답하라.
4. S-러너와 T-러너가 각각 어떤 방향의 오류를 범하기 쉬운지 설명하고, X-러너가 집단 크기가 불균형할 때 유리한 이유를 쓰라.
5. 인과 포레스트에서 정직한 추정을 하지 않으면 잎 사이의 효과 차이가 어떻게 왜곡되는가? 그 이유를 시험 출제의 비유로 설명하라.
6. BLP 기울기 $\beta_2$가 0.3이고 유의하게 0과 다르다면, 이질성의 존재와 추정된 CATE의 크기에 대해 각각 무엇을 말할 수 있는가?
7. [R Lab 13.2](rlab_13_2.md)에서 필요 기준 배정의 순편익이 정책 트리보다 작았던 이유를 자료 생성 구조로 설명하고, 실제 정책에서 필요 기준을 택할 수 있는 근거를 하나 들라.
8. 분위처치효과에서 90백분위(0.9 분위)의 효과가 음수로 추정되었다. ‘소득이 높은 사람은 사업으로 손해를 보았다’는 해석이 왜 바로 성립하지 않는지 설명하라.

## 더 읽을거리

- Wager, S., & Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. *Journal of the American Statistical Association, 113*(523), 1228–1242. 인과 포레스트와 정직한 추정의 출발점이다.
- Künzel, S. R., Sekhon, J. S., Bickel, P. J., & Yu, B. (2019). Metalearners for estimating heterogeneous treatment effects using machine learning. *Proceedings of the National Academy of Sciences, 116*(10), 4156–4165. S·T·X 러너를 직관적으로 비교한다.
- Chernozhukov, V., Demirer, M., Duflo, E., & Fernández-Val, I. (2025a). Fisher–Schultz lecture: Generic machine learning inference on heterogeneous treatment effects in randomized experiments, with an application to immunization in India. *Econometrica, 93*(4), 1121–1164. BLP·GATES·CLAN의 원전이며, 같은 호의 논평과 응답을 함께 읽으면 검증 방법의 쟁점이 보인다.
- Kitagawa, T., & Tetenov, A. (2018). Who should be treated? Empirical welfare maximization methods for treatment choice. *Econometrica, 86*(2), 591–616. 정책 학습의 기본 틀이다.
- Haushofer, J., Niehaus, P., Paramo, C., Miguel, E., & Walker, M. W. (2025). Targeting impact versus deprivation. *American Economic Review, 115*(6), 1936–1974. 필요 기준과 효과 기준의 상충을 실험 자료로 보인다.
- Bitler, M. P., Gelbach, J. B., & Hoynes, H. W. (2006). What mean impacts miss: Distributional effects of welfare reform experiments. *American Economic Review, 96*(4), 988–1012. 분위처치효과의 정책 응용 고전이다.

---
[← 제13장 자료 목록](README.md) · [전체 목록](../README.md)
