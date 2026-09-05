library(DBI)
library(RPostgres)
library(tidyverse)
library(readr)
library(tidyr)
library(arrow)
library(ggplot2)
library(dplyr)

DB_USER <- "postgres"
DB_PASSWORD <- "1234"
DB_HOST <- "localhost"
DB_PORT <- 5432
DB_NAME <- "postgres"

con <- dbConnect(
  RPostgres::Postgres(),
  user     = DB_USER,
  password = DB_PASSWORD,
  host     = DB_HOST,
  port     = DB_PORT,
  dbname   = DB_NAME
)

query <- "SELECT * FROM final_df"
df <- dbGetQuery(con, query)
write.csv(df, 'df.csv')
View(df)

dbDisconnect(con)

# ==============
# EDA 
# ==============
df <- read_csv("C:/Users/USER/Desktop/포트폴리오/olist/df.csv")
nrow(df)
# 리뷰가 있는 전체 주문 40726개 


colSums(is.na(df))

df %>% filter(is.na(total_price)) %>% 
  summarise(total_freight_value_na = sum(is.na(total_freight_value)),
            total_order_items_na = sum(is.na(total_ordered_items)), 
            total_price_na = n())
table(df$order_status[is.na(df$order_delivered_customer_date)])
# order_delivered_customer_date  1864개 -> 대부분 주문 취소, 배송 중, 승선, 주문 체결 등 배달이 되지않은 상황
# total_ordered_items, total_price, total_freight_value 모두 607개 -> 모두 같은 행에서 결측치가 발생




df$order_delivered_customer_date <- as.POSIXct(df$order_delivered_customer_date)
df$order_estimated_delivery_date <- as.POSIXct(df$order_estimated_delivery_date)
min(df$order_delivered_customer_date, na.rm = TRUE)
max(df$order_delivered_customer_date, na.rm = TRUE)

table(df$order_status[is.na(df$total_price)])
table(df$review_score[is.na(df$total_price)])
# total_ordered_items, total_price, total_freight_value 607개 결측치 중 대부분이 order_status (주문상황): canceled (canceled), unavailable (408) 처럼 주문 체결이 되지 않아 배송이 안된 주문들
# 그리고 해당 행들의 review_score는 대부분 1점 (607개 행 중에서 점수 1점이 423개) 




num_cols <- c('review_score', 'total_ordered_items', 'total_price', 'total_freight_value')
df <- df %>% mutate(across(all_of(num_cols), as.numeric))
cat_cols <- c("customer_city", "customer_state", "order_status")
summary(df[num_cols])

par(mfrow = c(2,2))
for (col in num_cols) {
  boxplot(df[[col]], main = paste(col, "- distribution"), horizontal = TRUE)
}

for (col in num_cols) {
  hist(df[[col]], main = paste(col, "- distribution"), horizontal = TRUE)
}
# 평균 리뷰 점수가 3.671점, 중앙값 5점으로 대부분 리뷰점수가 높음 
# 데이터 관측기간 (2016~2018) 2년이라는 대략적인 관측기간동안 전반적으로 재구매가 적고, 고객별 주문행 1행의 단일 주문이 많음
# 주문 당 구매가격의 중앙값은 91헤알인데, 평균이 154헤알. 극단치가 평균을 끌어올리는 형태이며, 이건 총 배송비 (total_freight_value)도 비슷한 패턴을 보여줌 -> 즉, 두 컬럼에는 극단치가 존재함


# 구매자들 위치 분포
library(leaflet)

leaflet(df) %>% addTiles() %>% 
  addCircleMarkers(
    lng = ~customer_lng,
    lat = ~customer_lat,
    radius = 1,
    color = "blue",
    label = ~customer_state
  )

leaflet(df) %>%
  addTiles() %>%
  addCircleMarkers(
    lng = ~customer_lng, 
    lat = ~customer_lat,
    radius = 3,
    clusterOptions = markerClusterOptions()  
  )

# 구매자 주 별 분포 크기
state_summary <- df %>% group_by(customer_state) %>%
  summarise(lat_mean = mean(customer_lat, na.rm = TRUE),
            lng_mean = mean(customer_lng, na.rm = TRUE),
            sample_size = n())

leaflet(state_summary) %>%
  addTiles() %>%
  addCircleMarkers(
    lng = ~lng_mean,
    lat = ~lat_mean,
    radius = 8,
    color = "blue",
    label = ~paste0(customer_state, " (", sample_size, ")"),
    labelOptions = labelOptions(noHide = TRUE, direction = "auto")
  )
nrow(df) 
(16500 + 5690 + 4710 + 2019 + 1867) / nrow 
# 주로 상파울루 (SP)와 지역 근처 주에 구매자들이 몰려 있음
# 예를 들어, 주문 샘플 표본 크기 TOP5를 차지하는 (SP + RJ + MG + RS + PR) 모두 수도 상파울루 근처이며
# 해당 샘플들의 크기는 전체 샘플 크기 40726개 중에서 약 30786개로 약 76%를 차지 -> olist 주 매출은 상파울루와 그 주변 지역에서 발생



#============================================================================
# TF-IDF: 각 하위 리뷰 점수대에서 코멘트로 유난히 많이 등장하는 불만족 사유는?
#============================================================================
library(tidytext)
review_message <- df %>% group_by(review_score) %>% mutate(paste(review_comment_message))

uni_word_counts <- df %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 1) %>% count(review_score, word, sort = TRUE)
big_word_counts <- df %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 2) %>% count(review_score, word, sort = TRUE)
tri_word_counts <- df %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 3) %>% count(review_score, word, sort = TRUE)

tfidf_result_unigrams <- uni_word_counts %>% bind_tf_idf(term = word, document = review_score, n=n)
tfidf_result_biggrams <- big_word_counts %>% bind_tf_idf(term = word, document = review_score, n=n)
tfidf_result_trigrams <- tri_word_counts %>% bind_tf_idf(term = word, document = review_score, n=n)


View(tfidf_result_unigrams %>% group_by(review_score) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>%  arrange(review_score, desc(tf_idf)))
View(tfidf_result_biggrams %>% group_by(review_score) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>% arrange(review_score, desc(tf_idf)))
View(tfidf_result_trigrams %>% group_by(review_score) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>% arrange(review_score, desc(tf_idf)))

write.csv(tfidf_result_unigrams %>% group_by(review_score) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>%  arrange(review_score, desc(tf_idf)), row.names = FALSE, fileEncoding = "UTF-8", 'uni_tf_idf.csv')
write.csv(tfidf_result_biggrams %>% group_by(review_score) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>%  arrange(review_score, desc(tf_idf)), row.names = FALSE, fileEncoding = "UTF-8", 'big_tf_idf.csv')
write.csv(tfidf_result_trigrams %>% group_by(review_score) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>%  arrange(review_score, desc(tf_idf)), row.names = FALSE, fileEncoding = "UTF-8", 'tri_tf_idf.csv')

# bigrams (단어 2개 기준)
# 리뷰 1점 주요 등장 단어: 'e nenhuma' (25번), 'mais compro' (22번), 'entra em' (21번), 'não comprem' (20번), 'nenhum retorno' (35번), 'nunca chegou' (19번), 'do dinheiro' (32번), 'já passou' (52번), 'quero a' (24번), 'muito insatisfeita' (23번)
# 리뷰 2점 주요 등장 단어: '1 quero' (4번), 'a borda' (4번), 'de apoio' (4번), '4 toners' (3번), 'as 48h' (3번), 'aussie moist' (3번), 'com nome' (3번), 'comunicar com' (3번), 'copo não' (3번), 'defeito espero' (3번), 'do amarelo' (3번), 'entregas só' (3번), 'errado preciso' (3번), 'impossível de' (3번), 'já comuniquei' (3번), 'maggion aro' (3번), 'no encaixe' (3번), 'paguei pelas' (3번), 's8 plus' (3번), 'ser tão' (3번), 'também era' (3번), 'tela e' (3번), 'é outra' (3번)
# 리뷰 3점 주요 등장 단어: '3 estrelas' (6번), 'comprando o' (4번), 'da costura' (4번), 'dos parafusos' (4번), 'frete o' (4번), 'houve muita' (4번), 'para fixar' (4번), 'solta não' (4번), 'momento só' (6번), 'uma tentativa' (6번)

# trigrams (단어 3개 기준)
# 리뷰 1점 주요 등장 단어: 'nunca mais compro' (22번), 'e ate agora' (38번), 'entra em contato' (19번), 'de respeito com' (33번), 'e recebi apenas' (55번), 'momento o produto' (17번), 'não tive retorno' (27번), 'compra e não' (15번), 'consigo contato com' (15번), 'o momento o' (14번)
# 리뷰 2점 주요 등장 단어: 'e recebi apenas' (14번), '2 entregas só' (3번), 'a que está' (3번), 'com defeito espero' (3번), 'comprada para presentear' (3번), 'defeito espero que' (3번), 'demore muito a' (3번), 'muito a troca' (3번), 'não funciona com' (3번), 'pois foi comprada' (3번), 'preta e chegou' (3번), 'que um produto' (3번), 'somente 1 quero' (3번), 'troca pois foi' (3번)
# 리뷰 3점 주요 등장 단어: 'com o vidro' (4번), 'bom dia recebi' (6번), 'produto um pouco' (6번), '3 estrelas pois' (3번), 'a respectiva nota' (3번), 'características do produto' (3번), 'controle remoto não' (3번), 'dei 3 estrelas' (3번), 'dia recebi meu' (3번), 'do prazo entretanto' (3번), 'dos produtos porém' (3번), 'e comprei 3' (3번), 'embalagem estava aberta' (3번), 'entregue por outra' (3번), 'estava aberta e' (3번), 'frete mas tive' (3번), 'houve muita demora' (3번), 'mas foi resolvido' (3번), 'no prazo demorou' (3번), 'não é só' (3번), 'o lençol de' (3번), 'pedido nao recebi' (3번), 'pois não cabe' (3번), 'por conta de' (3번), 'produto bom só' (3번), 'produto vem com' (3번), 'qualidade fosse melhor' (3번), 'que a culpa' (3번), 'que demorou demais' (3번), 'respectiva nota fiscal' (3번), 'retirar meu produto' (3번), 'sem a respectiva' (3번), 'só não me' (3번), 'veio com os' (3번), 'vieram conforme o' (3번)

# 전반적인 리뷰 하락 요인: 
# 리뷰 1점 결과: 
# 1. 전체 상품 미배송 / 배송 지연: 'nunca chegou (절대 도착하지 않았다)', 'já passou (이미 지났다) (예상 도착시간이 지난 것으로 추정)', 'e ate agora (그리고 지금까지도)'
# 2. 회신 요청에 미대응: 'nenhum retorno (아무런 회신도 없음)', 	'não tive retorno	(회신을 받지 못했다)', 
# 3. 상품 품질 불만족: 'muito insatisfeita	(매우 불만족한)', 'não comprem (구매하지 마세요)', 
# 4. 일부 상품 미배송: 	'e recebi apenas	(그리고 나는 오직 ~만 받았다)', 

# 리뷰 2점 결과: 
# 1. 상품 품질 불만족: 'no encaixe	(조립/끼움 부분에) (상품 특정 부분 결함으로 추정)', 'defeito espero	(결함, 나는 기대한다)', 'com defeito espero	(결함이 있음, 나는 기대한다)', 'defeito espero que	(결함, 나는 ~하길 기대한다)', 'não funciona com	(~와 작동하지 않는다)', 'troca pois foi	(교환, 왜냐하면 ~였기 때문에)'
# 2. 잘못된 상품의 배송: 'é outra	(다른 것이다) (물건 사진과 다른 물건이 도착한 것으로 추정)', 'errado preciso	(잘못됨, 나는 필요하다)', 
# 3. 일부 상품 미배송: 'e recebi apenas	(그리고 나는 오직 ~만 받았다)', 'somente 1 quero (오직 1개, 나는 원한다)'
# 4. 전체 상품 미배송 / 배송 지연: 	'demore muito a	(~하는 데 매우 오래 걸리다)', 

# 리뷰 3점 결과:
# 1. 높은 배송비: 'frete o	(배송비가~)', 'frete mas tive (배송비, 하지만 나는 겪었다)'
# 2. 전체 상품 미배송 / 배송지연: 'houve muita demora	(매우 많은 지연이 있었다)', 'no prazo demorou	(기한 내, 지연되었다)', 'pedido nao recebi (주문, 나는 받지 못했다)', 'que demorou demais	(너무 오래 걸렸다는 것)'
# 2. 상품 품질 불만족: 'solta não	(풀리지 않는)', 'produto um pouco	(상품이 약간)', 'controle remoto não (리모컨이 ~하지 않다)', 'qualidade fosse melhor	(품질이 더 나았더라면)'
# 3. 포장 이슈: 'embalagem estava aberta (포장이 열려있었다)', 'estava aberta e	(열려있었다, 그리고)'




# 원문확인
library(stringr)

bigram_patterns <- c(
  "e nenhuma", "mais compro", "entra em", "não comprem", "nenhum retorno",
  "nunca chegou", "do dinheiro", "já passou", "quero a", "muito insatisfeita",
  "1 quero", "a borda", "de apoio", "4 toners", "as 48h",
  "aussie moist", "com nome", "comunicar com", "copo não", "defeito espero",
  "do amarelo", "entregas só", "errado preciso", "impossível de", "já comuniquei",
  "maggion aro", "no encaixe", "paguei pelas", "s8 plus", "ser tão",
  "também era", "tela e", "é outra",
  "3 estrelas", "comprando o", "da costura", "dos parafusos", "frete o",
  "houve muita", "para fixar", "solta não", "momento só", "uma tentativa"
)

trigram_patterns <- c(
  "nunca mais compro", "e ate agora", "entra em contato", "de respeito com",
  "e recebi apenas", "momento o produto", "não tive retorno", "compra e não",
  "consigo contato com", "o momento o",
  "2 entregas só", "a que está", "com defeito espero", "comprada para presentear",
  "defeito espero que", "demore muito a", "muito a troca", "não funciona com",
  "pois foi comprada", "preta e chegou", "que um produto", "somente 1 quero",
  "troca pois foi",
  "com o vidro", "bom dia recebi", "produto um pouco", "3 estrelas pois",
  "a respectiva nota", "características do produto", "controle remoto não",
  "dei 3 estrelas", "dia recebi meu", "do prazo entretanto", "dos produtos porém",
  "e comprei 3", "embalagem estava aberta", "entregue por outra", "estava aberta e",
  "frete mas tive", "houve muita demora", "mas foi resolvido", "no prazo demorou",
  "não é só", "o lençol de", "pedido nao recebi", "pois não cabe", "por conta de",
  "produto bom só", "produto vem com", "qualidade fosse melhor", "que a culpa",
  "que demorou demais", "respectiva nota fiscal", "retirar meu produto",
  "sem a respectiva", "só não me", "veio com os", "vieram conforme o"
)

bigram_regex <- paste(str_replace_all(bigram_patterns, "([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1"), collapse = "|")
trigram_regex <- paste(str_replace_all(trigram_patterns, "([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1"), collapse = "|")

result_bigram <- df %>%
  filter(review_score %in% c(1, 2, 3)) %>%
  filter(str_detect(review_comment_message, regex(bigram_regex, ignore_case = TRUE)))

result_bigram <- df %>% filter(review_score %in% c(1,2,3)) %>% filter(str_detect(review_comment_message, regex(bigram_regex, ignore_case = TRUE)))
result_trigram <- df %>% filter(review_score %in% c(1,2,3)) %>% filter(str_detect(review_comment_message, regex(trigram_regex, ignore_case = TRUE)))

View(result_bigram)
View(result_trigram)



#====================================================================
# LDA: 각 리뷰 점수 별 (1~3)로 코멘트 내용이 어떤 토픽으로 묶이는 가?
#====================================================================
# LDA 리뷰 점수 1
library(topicmodels)
library(tm)
library(stopwords)

pt_stopwords <- stopwords("pt")
review_score_one <- df %>% filter(review_score == 1) %>% filter(!is.na(review_comment_message)) %>% mutate(doc_id = row_number())


review_score_one_word_counts_uni <- review_score_one %>% unnest_tokens(word, review_comment_message) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)

review_score_one_word_counts_big <- review_score_one %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 2) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)

review_score_one_word_counts_tri <- review_score_one %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 3) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)


dtm_score_one_uni <- review_score_one_word_counts_uni %>% cast_dtm(document = doc_id, term = word, value = n)
dtm_score_one_big <- review_score_one_word_counts_big %>% cast_dtm(document = doc_id, term = word, value = n)
dtm_score_one_tri <- review_score_one_word_counts_tri %>% cast_dtm(document = doc_id, term = word, value = n)

lda_score_one_uni <- LDA(dtm_score_one_uni, k = 5, control = list(seed = 123))
lda_score_one_big <- LDA(dtm_score_one_big, k = 5, control = list(seed = 123))
lda_score_one_tri <- LDA(dtm_score_one_tri, k = 5, control = list(seed = 123))

lda_score_one_uni_result <- tidy(lda_score_one_uni, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))
lda_score_one_big_result <- tidy(lda_score_one_big, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))
lda_score_one_tri_result <- tidy(lda_score_one_tri, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))
View(lda_score_one_uni_result)
View(lda_score_one_big_result)
View(lda_score_one_tri_result)

write.csv(lda_score_one_uni, row.names = FALSE, fileEncoding = "UTF-8", 'LDA_score_one_uni.csv')
write.csv(lda_score_one_big, row.names = FALSE, fileEncoding = "UTF-8", 'LDA_score_one_big.csv')
write.csv(lda_score_one_tri, row.names = FALSE, fileEncoding = "UTF-8", 'LDA_score_one_tri.csv')


# LDA 리뷰 점수 2 
review_score_two <- df %>% filter(review_score == 2) %>% filter(!is.na(review_comment_message)) %>% mutate(doc_id = row_number())

review_score_two_word_counts_tri <- review_score_two %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 3) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)

dtm_score_two_tri <- review_score_two_word_counts_tri %>% cast_dtm(document = doc_id, term = word, value = n)

lda_score_two_tri <- LDA(dtm_score_two_tri, k = 5, control = list(seed = 123))

lda_score_two_tri_result <- tidy(lda_score_two_tri, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))
View(lda_score_two_tri_result)
write.csv(lda_score_two_tri_result, row.names = FALSE, fileEncoding = "UTF-8", 'LDA_score_two_tri.csv')


# LDA 리뷰 점수 3
review_score_three <- df %>% filter(review_score == 3) %>% filter(!is.na(review_comment_message)) %>% mutate(doc_id = row_number())

review_score_three_word_counts_tri <- review_score_three %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 3) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)

dtm_score_three_tri <- review_score_three_word_counts_tri %>% cast_dtm(document = doc_id, term = word, value = n)

lda_score_three_tri <- LDA(dtm_score_three_tri, k = 5, control = list(seed = 123))

lda_score_three_tri_result <- tidy(lda_score_three_tri, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))

View(lda_score_three_tri_result)
write.csv(lda_score_three_tri_result, row.names = FALSE, fileEncoding = "UTF-8", 'LDA_score_three_tri.csv')
# 리뷰 점수 1점의 전반적인 결과: '미배송 / 배송 지연'의 압도적 리뷰 하락의 기여
# bigram 확인결과: 5개의 토픽으로 나누었을 때, 5개의 토픽 공통으로 눈에 띄는 단어는 오로지 '미배송 / 배송 지연' 관련. 즉, 모든 토픽이 전반적으로 일치하는 현상이 발생 (예: 'estou aguardando'(나는 기다리고 있다)', ''não recebi'(나는 받지 못했다)', 'não chegou'(도착하지 않았다)', ''não chegou'(도착하지 않았다)' 등)
# trigram 확인 결과: 약간의 '결함 이슈', 그외 모든 토픽이 '미배송 / 배송 지연'으로 요약됨 (예: 'veio com defeito'(결함이 있는 채로 왔다)', 'não foi entregue'(배송되지 않았다)', 'estou aguardando o'(나는 ~을 기다리고 있다)', 'ainda não recebi'(아직 나는 받지 못했다)', 'não recebi meu'(나는 내 것을 받지 못했다)' · 'ainda não recebi'(아직 나는 받지 못했다)', 'não foi entregue'(배송되지 않았다)')

# 리뷰 점수 2점~3점의 전반적인 리뷰 결과도 리뷰 점수 1점의 경우랑 동일하다. 모든 토픽에 배송 지연 관련 단어만 '유독' 눈의 띄는 편이다. 이는 배송 지연' 카테고리가 너무 많아서, 단어를 기준으로 토픽을 나누는 의미가 없어보인다. 



# 리뷰 점수 1~3점대 주문들의 배송 지연율
df$days_order_delayed <- df$order_estimated_delivery_date - df$order_delivered_customer_date
df$is_order_delayed <- ifelse(df$days_order_delayed < 0, 1, 0)

df %>% filter(review_score %in% c(1,2,3)) %>% summarise(delayed_ratio = mean(is_order_delayed, na.rm = TRUE), low_review_count = n())
df %>% filter(review_score %in% c(4,5)) %>% summarise(delayed_ratio = mean(is_order_delayed, na.rm = TRUE), high_review_count = n())
# 확인 결과 하위 리뷰 점수대 (1~3) 전체 행 14341 기준 약 26% (약 3729개의 주문이)가 배송 지연 문제를 겪음. 생각보다 큰 비율은 아니였으며, 나머지 10612개 (74%) 주문은 배송 지연 문제가 아닌 다른 개별적 문제가 있었음



# 그럼 실제로 리뷰 점수가 1~3점인 리뷰 + 배송 지연이 되지 않은 주문 중에서 주로 발생하는 점수 하락 요인은? 
order_ontime <- df %>% filter(is_order_delayed == 0, review_score %in% c(1,2,3)) %>% mutate(doc_id = row_number())

review_score_low_word_counts_big <- order_ontime %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 2) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)
review_score_low_word_counts_tri <- order_ontime %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 3) %>% filter(!word %in% pt_stopwords) %>% 
  filter(str_detect(word, "[a-zà-ú]")) %>% count(doc_id, word, sort = TRUE)

dtm_score_low_big <- review_score_low_word_counts_big %>% cast_dtm(document = doc_id, term = word, value = n)
dtm_score_low_tri <- review_score_low_word_counts_tri %>% cast_dtm(document = doc_id, term = word, value = n)

lda_score_low_big <- LDA(dtm_score_low_big, k = 4, control = list(seed = 123))
lda_score_low_tri <- LDA(dtm_score_three_tri, k = 4, control = list(seed = 123))

lda_score_low_big_result <- tidy(lda_score_low_big, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))
lda_score_low_tri_result <- tidy(lda_score_low_tri, matrix = "beta") %>% group_by(topic) %>% slice_max(beta, n = 10) %>% ungroup() %>% arrange(topic, desc(beta))

write.csv(lda_score_low_big_result, row.names = FALSE, fileEncoding = "UTF-8", 'lda_score_low_big_result.csv')
write.csv(lda_score_low_tri_result, row.names = FALSE, fileEncoding = "UTF-8", 'lda_score_low_tri_result.csv')
write.csv(order_ontime, row.names = FALSE, fileEncoding = "UTF-8", 'order_ontime.csv')

not_received_pattern <- "não recebi|nao recebi|não chegou|nao chegou|ainda não recebi"

df %>%
  filter(order_status == "delivered", is_order_delayed == 0, review_score %in% c(1,2,3)) %>%
  mutate(claims_not_received = str_detect(review_comment_message, regex(not_received_pattern, ignore_case = TRUE))) %>%
  summarise(
    total = n(),
    not_received_count = sum(claims_not_received, na.rm = TRUE),
    pct = round(100 * not_received_count / total, 1)
  )
# ontime 배송을 위주로 주문을 필터링 했던 경우에도 LDA 모델 결과 단어 토픽은 아직도 '미배송 / 배송 지연' 문제로 묶이는 경우가 대부분
# 이후 하위리뷰 (1~3점)중에서 배송지연을 겪지 않은 (예상 도착 시간보다 빨리 도착한 주문) 주문을 대상으로 데이터를 필터링하고 AI 탐색을 맡긴 결과 새로운 문제에 직면 했는데, 그건 바로 '오배송 문제' (애초에 배송이 되지않았음에도 불구하고 배송 완료된 주문들)
# 탐색 결과, 실제로 배송 지연이 되지않고 배송 완료 된 상품 중에서, 미배송 / 배송지연 문제를 겪고 있는 고객이 약 774명으로 전체 8.3%, '미배송 / 배송지연' 관련 일부 단어만 가지고 추출한 결과이기 때문에 오배송 주문은 더 많을 수 있음. 





# ======================================================================
# 리뷰 점수 하락 주 요인들의 추가 분석
# 리뷰 하락 주 요인:
# 거리 관련 -> 높은 배송비
# 구매자와 판매자 지역관련 -> 미배송 / 배송지연
# 판매자 관련 -> 포장 이슈, 일부 상품 미배송, 좋지않은 상품 품질, 회신 요청에 미대응
# ======================================================================
# 실제로, 높은 배송비가 주는 리뷰 점수 하락의 영향이 큰가?
summary(df$total_freight_value)
nrow(df %>% filter(total_freight_value >= 27.39)) / nrow(df)
df %>% filter(total_freight_value >= 27.39) %>% summarise(delayed_ratio = mean(is_order_delayed, na.rm = TRUE), mean_score = mean(review_score, na.rm = TRUE)) 
df %>% summarise(mean_score = mean(review_score, na.rm = TRUE))

t_material <- df %>% mutate(is_freight_high = ifelse(total_freight_value >= 27.39, 1, 0)) %>% filter(is_order_delayed == 0)
t.test(review_score ~ is_freight_high, data = t_material, val.equal = FALSE)
wilcox.test(review_score ~ is_freight_high, data = t_material)
effectsize::hedges_g(review_score ~ is_freight_high, data = t_material)
# 주문 지연이 되지않은 행 + 총 배송비가 Q3 (27.39)가 넘어가는 행을 필터링하고, 개별적인 통계검정 결과:
# 비모수 / 모수 검정 둘 다 P_value < 0.05로 두 그룹 간 차이가 유의함. 따라서, 총 배송비가 Q3보다 높은 주문들의 리뷰점수가 평균적으로 낮다.
# 효과 크기 결과 0.32로, 해당 평균 차이가 약 중간정도로 보인다. 



# 주로 배송 지연 문제를 겪는 구매자들의 거주 지역은 어디 인가?
t.test(review_score ~ is_order_delayed, data = df, val.equal = FALSE)
wilcox.test(review_score ~ is_order_delayed, data = df)
View(df %>% group_by(customer_state) %>% summarise(count_invoice = n()) %>% arrange(desc(count_invoice)))
View(df %>% group_by(customer_state) %>% summarise(total_order_delayed = sum(is_order_delayed, na.rm = TRUE)) %>% arrange(desc(total_order_delayed)))
# 배송지연 문제를 겪은 주문들의 리뷰 점수가 대체적으로 낮다. (통계적으로 유의, 비모수 / 모수 p_value < 0.05)
# 다만, 배송 지연을 겪는 최대지역과 최대 주문 지역 (상파울루를 포함한 그 주변)이 같아, 어느 지역이 특징적으로 배송 지연 문제를 겪는지 확인이 어렵다. 따라서, 구매자가 무슨 물건을 주문 하느냐에 따라 상황이 변한다는 것이 중론이다.



# 나머지 이슈 '포장 이슈, 일부 상품 미배송, 좋지않은 상품 품질, 회신 요청에 미대응'에 대한 review_score 점수 차이가 있는가?
packaging_pattern <- "embalagem|veio com defeito|danificad|quebrad|estragou|amassad|violad"
partial_delivery_pattern <- "recebi apenas|recebi somente|recebi só|faltou|falta um|somente 1|só um|não recebi todos|dos [0-9]+ .* apenas"
bad_quality_pattern <- "não funciona|nao funciona|péssima qualidade|pessima qualidade|baixa qualidade|inferior ao que|não é original|nao e original|frágil|fragil"
no_response_pattern <- "não entraram em contato|nao entraram em contato|não respondem|nao respondem|sem resposta|nenhum retorno|não obtive resposta|ninguém liga|sem retorno"

df <- df %>%
  mutate(
    complaint_category = case_when(
      str_detect(review_comment_message, regex(partial_delivery_pattern, ignore_case = TRUE)) ~ "partial_delivery",
      str_detect(review_comment_message, regex(packaging_pattern, ignore_case = TRUE)) ~ "packaging",
      str_detect(review_comment_message, regex(bad_quality_pattern, ignore_case = TRUE)) ~ "bad_quality",
      str_detect(review_comment_message, regex(no_response_pattern, ignore_case = TRUE)) ~ "no_response",
      TRUE ~ "other"   
    )
  )

table(df$complaint_category)

kruskal.test(review_score ~ complaint_category, data = df)
oneway.test(review_score ~ complaint_category, data = df, var.equal = FALSE)
rstatix::games_howell_test(review_score ~ complaint_category, data = df)
rstatix::dunn_test(review_score ~ complaint_category, p.adjust.method="bonferroni", data = df) %>% filter(p.adj < 0.05) %>% print()
# anova 검정 + 비모수 / 모수 사후 검정 결과, 나머지 점수 하락 요인 끼리 리뷰 점수 차이가 있다. 
# 무엇보다도 두 사후 검정(비모수 Dunn's / 모수 Games-Howell)의 결론이 완전히 일치

# dunn_test 사후분석 결과: 
# 상품 품질 이슈 vs 판매자 연락 두절 / 미대응: statistic -3.62 (음수) → '판매자 연락 두절 / 미대응'이 '상품 품질 이슈'보다 review_score 낮음
# 상품 품질 이슈 vs 다른 이유 또는 높은 리뷰: statistic 23.7 (큰 양수) → '상품 품질 이슈'가 '다른 이유 또는 높은 리뷰'보다 **review_score가 훨씬 낮음** 
# 상품 품질 이슈 vs 포장이슈: statistic 5.11 (양수) → '상품 품질 이슈'가 '포장이슈'보다 review_score 낮음
# 판매자 연락 두절 / 미대응 vs 다른 이유 또는 높은 리뷰: statistic 16.7 (큰 양수) → '판매자 연락 두절 / 미대응'가 '다른 이유 또는 높은 리뷰'보다 **review_score가 훨씬 낮음**
# 판매자 연락 두절 / 미대응 vs 포장이슈: statistic 6.94 (양수) → '판매자 연락 두절 / 미대응'이 '포장이슈'보다 review_score가 낮음
# 판매자 연락 두절 / 미대응 vs 일부 상품 미배송: statistic 4.23 (양수) → '판매자 연락 두절 / 미대응'가 '일부 상품 미배송'보다 review_score가 낮음
# 다른 이유 또는 높은 리뷰 vs 일부 상품 미배송: statistic -27.2 (음수) → '다른 이유 또는 높은 리뷰'가 '일부 상품 미배송'보다 review_score가 낮음
# 포장이슈 vs 일부 상품 미배송: statistic -4.83 (음수) → '포장이슈'가 '일부 상품 미배송'보다 review_score가 낮음

# 따라서 결과적으로 리뷰 점수 하락에 가장 영향을 주는 요인 순으로 정렬할 경우: 
# 1. 판매자 연락 두절 / 미대응 (제일 낮음)
# 2. 상품 품질 이슈
# 3. 포장이슈 ≈ 일부 상품 미배송
# 4. 다른 이유나 점수가 높은 리뷰 (제일 높음)


# ================================
# 추가 분석
# ================================

# 리뷰 점수가 비교적 낮은 판매자들을 추출하고, TF-IDF를 통해 판매자 별 문제점을 확인

# 설계: review_comment_message가 결측이 아닌 행 중에서, 한 주문에 여러 판매자가 아닌, 오직 한 판매자으로 구성된 행을 추출. (총 50097행 중에서 39299행이 추출 됨)
# 만약 한 주문에 여러 판매자가 있는 데이터 행을 전부 추출하여 분석할 경우, 중복 주문 행 (order_id)가 발생하여 review_score 집계 값으로 특정 판매자를 추출하거나, tf-idf로 리뷰 분석을 하는 과정에서 중복행으로 인해 특정 단어 횟수가 부풀려 지는 등 왜곡이 발생
# 이후 주문 판매 수가 5회 이상 내역이 존재하는 판매자들 중 평균 리뷰 점수가 2점 이하인 판매자들을 추출 후, tf-idf를 적용하여 각 판매자별 문제점을 확인

# 문제점: 주문 건 5회 이상, 리뷰점수 평균 2점 이하 판매자는 총 115명. 모든 판매자의 문제점을 확인하고, 특정 '문제 카테고리'로 묶는 것은 시간이 소비가 크기 때문에 AI에게 이 부분을 맡기기로 하였다.
# 문제는 그럼 tf-idf 사용이 필요한가? 라는 점이다. 따라서 ngram = trigram (단어를 3개씩 묶는 방법) + tf-idf 를 통해서 미리 판매자별로 지적되는 사항 (단어)을 추출하고, 이것은 AI에게 맡겨 판매자별 카테고리로 묶는 방법과 
# 판매자 115명을 원본 데이터에 매칭 시켜서, 리뷰 원문을 AI에게 그대로 맡겨 카테고리로 묶는 방법을 비교 하여, 두 결과를 통해 카테고리 별로 묶이는 판매자가 얼마나 일치하는 지 확인 하기로 하였다. 
# 그 결과, 판매자의 문제점이 단일 단어로도 확인이 가능한 경우가 두 결과에서 대다수 일치하였으나, '원문 그대로 AI에게 맡기는 방법'이 약 15% 더 정확한 카테고리 별 판매자 분류 결과를 보여 주었다. 
# 다만, 원문 그대로 맡기는 행위는 토큰 소비가 그 만큼 크기 때문에, tf-idf로 미리 판매자별 문제점이 되는 사항을 추출하고 넘기는 방법이 정확도 측면에서 덜 하나 AI 토큰 소비가 더 적다는 트레이드오프가 있었다. 
# 이 분석은 엄연히 프로젝트 목적과는 별개인 부분이기 때문에 더 나아가지 않고, 리뷰 점수가 주로 낮은 판매자들과 이 판매자들이 어떤 문제점을 가지는지 카테고리로 묶은 자료를 공개하면서 프로젝트를 마치기로 한다. 
DB_USER <- "postgres"
DB_PASSWORD <- "1234"
DB_HOST <- "localhost"
DB_PORT <- 5432
DB_NAME <- "postgres"

con <- dbConnect(
  RPostgres::Postgres(),
  user     = DB_USER,
  password = DB_PASSWORD,
  host     = DB_HOST,
  port     = DB_PORT,
  dbname   = DB_NAME
)

query_seller <- "SELECT * FROM seller_status"
df_seller <- dbGetQuery(con, query_seller)
write.csv(df_seller, 'df_seller.csv')
View(df_seller)

dbDisconnect(con)

table(df_seller$review_score)
sum(df_seller$review_score %in% c(1,2,3) == TRUE)
summary(df_seller$review_score)

low_score_seller <- df_seller %>% group_by(seller_id) %>% summarise(n_order = n(), mean_review_score = mean(review_score, na.rm = TRUE)) %>% 
  filter(n_order >= 5, mean_review_score <= 2) %>% arrange(mean_review_score)

seller_big_word_counts <- df_seller %>% filter(seller_id %in% low_score_seller$seller_id) %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 2) %>% 
  count(seller_id, word, sort = TRUE)
seller_tri_word_counts <- df_seller %>% filter(seller_id %in%  low_score_seller$seller_id) %>% unnest_tokens(word, review_comment_message, token = "ngrams", n = 3) %>% 
  count(seller_id, word, sort = TRUE)

seller_result_big <- seller_big_word_counts %>% bind_tf_idf(term = word, document = seller_id, n=n)
seller_result_tri <- seller_tri_word_counts %>% bind_tf_idf(term = word, document = seller_id, n=n)


View(seller_result_big %>% group_by(seller_id) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>%  arrange(seller_id, desc(tf_idf)))
View(seller_result_tri %>% group_by(seller_id) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>% arrange(seller_id, desc(tf_idf)))

seller_tri <- seller_result_tri %>% group_by(seller_id) %>% slice_max(tf_idf, n = 10) %>% ungroup() %>% arrange(seller_id, desc(tf_idf))
seller_df <- df_seller %>% filter(seller_id %in% low_score_seller$seller_id) %>% select(seller_id, review_score, review_comment_message)

write.csv(seller_tri, 'seller_tri.csv', row.names = FALSE)
write.csv(seller_df, 'seller_df.csv', row.names = FALSE)
