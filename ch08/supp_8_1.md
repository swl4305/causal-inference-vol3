# [보충 8.1] WWC가 허용하는 차등 이탈률

> 『계량 인과추론』 제8장 「민감도 분석과 부분식별」의 보조 자료입니다. 종이책 본문 8.4.3에서 이 자료를 안내합니다.

### 두 가지 판정 기준

What Works Clearinghouse(WWC)는 전체 이탈률과 차등 이탈률(처치집단과 비교 집단 이탈률 차이의 절댓값)의 조합으로 이탈이 만들 수 있는 편의를 계산하고, 잠재적 편의가 0.05 표준편차 이상이면 ‘높은 이탈’로 판정한다. 검토팀은 이탈이 개입과 관련될 가능성이 낮다고 볼 근거가 있으면 낙관적 판정 기준을, 그렇지 않거나 판단하기 어려우면 보수적 판정 기준을 쓴다. 아래 표는 두 기준에서 ‘낮은 이탈’로 인정되는 최대 차등 이탈률의 일부이다.

**WWC가 ‘낮은 이탈’로 인정하는 최대 차등 이탈률(%포인트)**

| 전체 이탈률 | 보수적 판정 기준 | 낙관적 판정 기준 |
|:--:|:--:|:--:|
| 10% | 6.3 | 10.9 |
| 20% | 5.4 | 10.0 |
| 30% | 4.1 | 8.2 |
| 40% | 2.6 | 6.0 |
| 50% | 1.0 | 3.7 |

출처: What Works Clearinghouse(2022, pp. 150–151)의 표에서 일부 행을 옮김. 같은 값이 WWC 표준 핸드북 4.0판 초안(2017)의 표 II.1에도 실려 있다.

### 표를 읽는 법

전체 이탈률이 높을수록 허용되는 차등 이탈률은 작아진다. 전체 이탈률이 58% 이상이면 보수적 판정 기준에서는 어떤 차등 이탈률도 ‘낮은 이탈’이 될 수 없다(What Works Clearinghouse, 2022). 예를 들어 전체 이탈률이 30%이고 차등 이탈률이 9.1%포인트인 실험은 두 기준을 모두 넘으므로 높은 이탈로 판정된다([R Lab 8.1](rlab_8_1.md)의 자료가 이 경우이다).

이탈이 낮은 개인 단위 무작위 실험은 최고 등급을 받을 수 있다. 이탈이 높으면 배정 전 두 집단의 특성이 비슷했음을 보여야 하고, 그래도 한 단계 낮은 등급(Meets WWC Standards With Reservations)까지만 받는다. 곧 이탈이 높은 무작위 실험은 배정 전 특성이 비슷한 비교 집단을 갖춘 준실험 설계와 같은 등급까지만 받을 수 있다(종이책 5.1.3).

### 기준을 쓸 때 기억할 것

이 기준은 ‘최대 허용 편의’를 얼마로 정하느냐에 가장 민감하다(Deke & Chiang, 2017). 0.05 표준편차라는 값은 WWC가 실질적으로 중요한 효과로 보는 0.25 표준편차에 비해 작다는 이유로 정해졌으며, 작은 효과도 중요한 분야라면 이 경계가 지나치게 관대할 수 있다. 또 이 기준은 연구들을 상대적으로 구분하는 데는 쓸모가 있지만 개별 연구의 편의를 절대적으로 판정해 주지는 않는다. 기준 통과 여부와 별도로, 종이책 8.4.4의 가중이나 경계로 발생할 수 있는 편의의 크기를 함께 보여 주는 것이 좋다.

### 참고문헌

Deke, J., & Chiang, H. (2017). The WWC attrition standard: Sensitivity to assumptions and opportunities for refining and adapting to new contexts. *Evaluation Review, 41*(2), 130–154. https://doi.org/10.1177/0193841X16670047

What Works Clearinghouse. (2022). *What Works Clearinghouse procedures and standards handbook, version 5.0* (WWC 2022008REV). National Center for Education Evaluation and Regional Assistance, Institute of Education Sciences, U.S. Department of Education.

---
[← 제8장 자료 목록](README.md) · [전체 목록](../README.md)
