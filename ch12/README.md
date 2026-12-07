# 제12장 합성통제법과 그 확장

『계량 인과추론』 제12장의 보조 자료입니다. 종이책에서 ‘▶ 보조 웹 [번호]’로 안내한 자료와 R 실습 파일을 모았습니다.

## 읽을거리와 실습

| 번호 | 제목 | 본문 위치 | 실습 파일 |
|---|---|---|---|
| [사례 12.1](case_12_1.md) | 테러가 없었다면 바스크 경제는 어떠했을까 | 12.1 |  |
| [사례 12.2](case_12_2.md) | 합성통제가 마리엘 보트리프트 논쟁을 만나다 | 12.2 |  |
| [현장 12.1](field_12_1.md) | 보육교사 임금 보전 기금은 일자리를 늘렸는가: 미국 워싱턴 DC의 기관 평가 | 12.5 |  |
| [현장 12.2](field_12_2.md) | 종량제봉투 값을 내리면 쓰레기가 늘어나는가: 부산 자치구의 합성통제 이중차분 | 12.7 |  |
| [R Lab 12.1](rlab_12_1.md) | 합성 캘리포니아와 위약 검정 | 12.4 | [ch12_rlab_12_1.R](ch12_rlab_12_1.R), [ch12_rlab_12_1_output.txt](ch12_rlab_12_1_output.txt) |
| [R Lab 12.2](rlab_12_2.md) | 같은 자료, 네 가지 반사실 | 12.7 | [ch12_rlab_12_2.R](ch12_rlab_12_2.R), [ch12_rlab_12_2_output.txt](ch12_rlab_12_2_output.txt) |

## 자료 파일

- [california_prop99.csv](california_prop99.csv)

  출처: Abadie, Diamond & Hainmueller(2010)의 캘리포니아 담배세(Proposition 99) 자료를 synthdid R 패키지(Arkhangelsky 외)가 긴 패널 형식으로 정리한 파일(`data/california_prop99.csv`)이다. synthdid 패키지의 라이선스는 GPL (>= 2) 또는 BSD-3-Clause이며, 이 파일도 같은 조건으로 다시 배포한다. 원자료: https://web.stanford.edu/~jhain/synthpage.html, 패키지: https://github.com/synth-inference/synthdid

## 실무용 패키지

[R Lab 12.2](rlab_12_2.md)는 원리를 보이려고 네 추정량을 직접 구현했습니다. 실제 분석에서는 종이책 표 12-4의 패키지를 쓸 수 있습니다. 판은 2026년 12월 7일에 CRAN과 각 패키지의 GitHub 저장소에서 확인한 것입니다. 패키지는 계속 갱신되므로 분석에 쓴 판을 `packageVersion("패키지 이름")`이나 `sessionInfo()`로 기록해 두십시오.

| 패키지 | 방법(표 12-4) | 배포처 | 확인한 판 |
|---|---|---|---|
| Synth | 합성통제 | CRAN | 1.1-10 |
| augsynth | 증강 합성통제, 부분 풀링 합성통제 | GitHub(ebenmichael/augsynth) | 0.2.0 |
| synthdid | 합성 이중차분 | GitHub(synth-inference/synthdid) | 0.0.9 |
| fect | 패널 반사실 추정량 | CRAN | 2.4.5 |
| scinference | 컨포멀 추론 | GitHub(kwuthrich/scinference) | 0.0.0.9000 |
| scpi | 예측구간 | CRAN | 4.0.1 |

```r
# CRAN에 있는 패키지
install.packages(c("Synth", "fect", "scpi"))

# GitHub에만 있는 패키지(remotes 패키지로 설치)
install.packages("remotes")
remotes::install_github("ebenmichael/augsynth")       # 증강 합성통제
remotes::install_github("synth-inference/synthdid")   # 합성 이중차분
remotes::install_github("kwuthrich/scinference")      # 컨포멀 추론

# 설치한 판 확인
sapply(c("Synth", "augsynth", "synthdid", "fect", "scinference", "scpi"),
       function(p) as.character(packageVersion(p)))
```

## 복습 문제와 더 읽을거리

종이책 장 끝의 ‘▶ 복습 문제와 더 읽을거리: 보조 웹 12장’이 가리키는 자료입니다.

- [제12장 복습 문제와 더 읽을거리](review_12.md)

---
[← 전체 목록](../README.md)
