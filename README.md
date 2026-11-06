# Olist Brazilian E-Commerce — Low Review Score Analysis

낮은 리뷰 점수의 리뷰 코멘트를 탐색해 점수 하락 요인을 추출하고, 해당 요인들이 실제로 리뷰 점수에 얼마나 영향을 주는지 검증한다.
(+ 리뷰 점수가 평균적으로 낮은 판매자들은 주로 어떤 '문제 카테고리'로 묶이는가?)

> 세부 EDA, TF-IDF/LDA 전체 결과, 통계 검증 상세 수치는 [docs/DETAILED_ANALYSIS.md](docs/DETAILED_ANALYSIS.md) 참고

---

## 핵심 결과

- **배송 지연/미배송은 저평점의 표면적 원인처럼 보이지만, 실제 비중은 제한적이다.** 낮은 평점(1~3점) 리뷰의 텍스트 토픽은 대부분 배송 관련 표현에 쏠려 있었지만, 실제 배송 지연 주문은 저평점 전체의 약 26%에 불과했음
- **'배송완료'로 기록되었지만 실제로는 도착하지 않은 오배송 사례를 추가로 발견** — 배송 지연이 없는 저평점 주문만 필터링해도 LDA 토픽이 여전히 '미수령' 단어로 수렴, 원문 확인 결과 약 8.3%(774건)가 시스템상 배송완료 처리됐지만 실제로는 미수령
- 저평점 실질 요인 4개(포장 문제, 일부 상품 미배송, 상품 품질 불량, 판매자 무응답)를 Kruskal-Wallis + 사후검정(Dunn's/Games-Howell)으로 검증, 비모수/모수 결과가 전 구간에서 일치
  - **판매자 연락 두절/무응답**이 review_score를 가장 크게 낮추는 요인
  - 그다음 **상품 품질 불량**
  - **포장 문제**와 **일부 상품 미배송**은 상대적으로 영향이 작고 서로 유의한 차이 없음
- 배송비도 유의한 하락 요인: 배송 지연 없는 주문 중 총 배송비 상위 25%(Q3, 27.39헤알) 초과 시 review_score 유의하게 낮음 (효과크기 0.32, 중간 수준)
- (참고) 저평점 판매자 115명을 TF-IDF 자동분류 vs 리뷰 원문 AI 직접분류로 비교한 결과 **일치율 약 85%** — 원문 직접 분류가 정확도는 높으나 토큰 비용이 더 큼

## 태블로 visualisation 링크 
- [태블로 시각화 EDA 링크](https://public.tableau.com/shared/9TYQDC9BM?:display_count=n&:origin=viz_share_link)

## 데이터

**Brazilian E-Commerce Public Dataset by Olist** — [Kaggle 링크](https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce)

브라질 최대 이커머스 플랫폼 Olist가 공개한 실제 거래 데이터. 2016~2018년 사이 약 10만 건의 주문 정보. 주문/결제/배송/상품/판매자/고객/리뷰/지리정보(우편번호 기반 위경도)가 별도 테이블로 분리되어 있으며, 판매자명 등 민감 정보는 익명화(Game of Thrones 가문 이름으로 치환)되어 있음.

### 주요 변수

| 변수명 | 설명 |
|---|---|
| order_id | 주문 고유 ID |
| customer_lat/lng/city/state | 고객 위치 정보 |
| seller_id, seller_lat/lng/city/state | 판매자 ID 및 위치 |
| order_status | 주문 상태 (배송완료/취소/처리중 등) |
| is_order_delayed | 배송 지연 여부 (파생 변수) |
| review_score | 리뷰 점수 (1~5점) |
| review_comment_message | 리뷰 코멘트 원문 (포르투갈어) |
| total_ordered_items / total_price / total_freight_value | 주문당 집계 변수 |
| complaint_category | 리뷰 코멘트 기반 불만 카테고리 (파생 변수) |

## 분석 테이블 설계 — 중복 문제와 해결

한 주문에 여러 물건이 담기면 order_id 기준 중복 행이 발생해 TF-IDF 같은 카운트 기반 알고리즘이 왜곡될 수 있으므로 배송일자·주문상태처럼 실제로는 단일 값인 변수는 그대로 집계했고, `product_id`·`seller_id`처럼 주문 내에서 값이 달라지는 변수는 제거해 리뷰 중심 분석으로 범위를 좁혔습니다 (그 대신 "판매자별 저평점 원인"은 후반부에 별도 분석으로 보완). 가격·배송비·아이템 수는 `total_price`, `total_freight_value`, `total_ordered_items`로 order_id당 단일 값으로 재집계했습니다.

## 사용된 텍스트 분석 알고리즘

- **N-gram**: 문장을 몇 단어 단위로 자를지 정하는 방식 (Bigram=2단어, Trigram=3단어 조합)
- **TF-IDF**: 특정 문서에서 유난히 많이 등장하면서 다른 문서에는 드문 단어에 높은 점수를 부여해 그 문서를 대표하는 단어를 추출
- **LDA**: 문서 전체를 지정한 토픽 개수만큼 분해해 문서가 어떤 주제들로 구성되어 있는지 확률적으로 보여줌

## 분석 흐름

1. **SQL**: PostgreSQL에서 주문/고객/판매자/리뷰/지리정보 테이블을 order_id 기준으로 조인, 중복 발생 변수는 집계 처리하여 분석용 단일 마트 테이블 생성
2. **EDA**: 결측치·이상치 확인, 리뷰 점수 분포 및 지역별 주문 분포 파악
3. **TF-IDF**: 리뷰 점수대(1~3점)별로 유난히 많이 등장하는 단어(Bigram/Trigram)를 추출해 1차 하락 요인 후보 도출
4. **LDA**: 토픽 모델링으로 재검증 → 대부분 토픽이 '배송 지연'에 쏠리는 현상을 발견하고, 원인을 추적하는 과정에서 '오배송' 문제를 추가로 발견
5. **통계 검증**: TF-IDF로 도출한 요인들이 실제로 review_score에 유의한 영향을 미치는지 R에서 비모수/모수 검정으로 교차 검증 (Wilcoxon, Kruskal-Wallis, Dunn's test, Games-Howell test, Cramér's V)
6. **추가 분석(참고용)**: 평균 리뷰 점수가 낮은 판매자 115명을 추출해 TF-IDF 기반 자동 분류와 원문 기반 AI 분류 결과를 비교, 판매자별 문제 카테고리 정리

## Output

`output/` 폴더에 다음 산출물을 포함:
- TF-IDF 상위 키워드로 분류한 저평점 판매자 문제 유형 분류 (텍스트)
- AI를 이용한 재분류 결과 (원문 검증 반영, 배타적 분류) (텍스트)

`tableau/` 폴더에 추가 EDA 시각화(`03_few_eda_extra_tableau_visualisation`) 포함.

## 프로젝트 구조

```
olist-review-analysis/
├── README.md
├── requirements.txt
├── .gitignore
├── docs/
│   └── DETAILED_ANALYSIS.md      # 상세 EDA, TF-IDF/LDA 전체 결과, 통계 검증
├── output/
│   ├── seller_categories.txt              # TF-IDF 기반 저평점 판매자 문제 유형
│   └── seller_categories_verified.txt     # AI 재분류 결과 (원문 검증 반영)
├── tableau/
│   └── 03_few_eda_extra_tableau_visualisation
├── 01_sql/
├── notebooks/
```
