library(rvest)
library(tidyverse)

# 1. Создаём список всех страниц с нужным тегом:
pages <- 1:40
base_url <- "https://www.culture.ru/literature/poems/tag-o-rodine?page="

urls <- paste0(base_url, pages)

# 2. Функция для парсинга списка стихов на одной странице
scrape_poems <- function(url){
  page <- read_html(url, encoding = "UTF-8")
  
  poems_tbl <- tibble(
    "Автор" = page |> html_elements(".nqRUR") |> html_text2(),
    "Название" = page |> html_elements("._6XUM3") |> html_text2(),
    "link" = page |> html_elements("a.ICocV") |> html_attr("href")
  )
  
  return(poems_tbl)
}

# 3. Собираем таблицы со всех страниц и объединяем

poems_tbl <- map_df(urls, scrape_poems)
poems_tbl <- poems_tbl |> 
  mutate(link = paste0("https://www.culture.ru", link))

library(stringr)

poems_tbl <- poems_tbl %>%
  mutate(Автор = str_remove(Автор, "^Автор:") %>% str_trim())

# 4. Функция для получения полного текста стихотворения по ссылке

get_text <- function(url) {
  page <- read_html(url, encoding = "UTF-8")
  page |> 
    html_elements(".qPf9A .xZmPc") |> 
    html_text2() |> 
    paste(collapse = " ")
}

# 5. Добавляем текст стихов в таблицу

poems_full <- poems_tbl |> 
  mutate(Текст = map_chr(link, get_text)) |> 
  select(-link)

poems_final <- poems_full |> 
  mutate(Текст = str_remove(Текст, "\\d{4} г\\.$"))

# 6. Сортируем по авторам

poems_by_author <- poems_final %>%
  group_by(Автор) %>%
  summarise(Текст = paste(Текст, collapse = " "), .groups = "drop")

# 7. Аннотируем

library(udpipe)
#udpipe_download_model(language = "russian-syntagrus")
russian_syntagrus <- udpipe_load_model(file = "russian-syntagrus-ud-2.5-191206.udpipe")

rodina_annotate <- udpipe_annotate(
  russian_syntagrus, 
  x = poems_by_author$Текст,
  doc_id = poems_by_author$Автор
)

library(tidyverse)
rodina_pos <- as_tibble(rodina_annotate) 

# 8. Удаляем стоп-слова

library(stopwords)

stop_words <- stopwords("ru")
rodina_clean <- as_tibble(rodina_annotate)  |>  
  filter(!lemma %in% stop_words)

stop_words <- stopwords("ru")
rodina_clean <- rodina_pos |>  
  filter(!lemma %in% stop_words) |> 
  filter(!upos %in% c("PUNCT"))

# 8. Создаём общую таблицу с токенами и отдельно для частей речи

rodina_all <- rodina_clean |> 
  select(doc_id, lemma) |> 
  rename(author = doc_id, word = lemma) |> 
  mutate(word = tolower(word))

rodina_noun <- rodina_clean |> 
  filter(upos %in% c("NOUN")) |> 
  select(doc_id, lemma) |> 
  rename(author = doc_id, word = lemma) |> 
  mutate(word = tolower(word))

rodina_verb <- rodina_clean |> 
  filter(upos %in% c("VERB")) |> 
  select(doc_id, lemma) |> 
  rename(author = doc_id, word = lemma) |> 
  mutate(word = tolower(word))

rodina_adj <- rodina_clean |> 
  filter(upos %in% c("ADJ")) |> 
  select(doc_id, lemma) |> 
  rename(author = doc_id, word = lemma) |> 
  mutate(word = tolower(word))

library(tidytext)
#абсолютная частота
super_ALL_counts <- rodina_all  |> 
  count(word, sort = T) |> 
  ungroup()

#относительная частотность для всех слов
author_ALL_counts <- rodina_all  |> 
  count(author, word, sort = T) |> 
  ungroup()

total_counts_ALL <- author_ALL_counts |> 
  group_by(author) |> 
  summarise(total = sum(n))

#TF-IDF для всех слов

ALL_tf <- author_ALL_counts |> 
  left_join(total_counts_ALL)|> 
  mutate(tf = round((n / total), 5))

author_ALL_tfidf <- ALL_tf |> 
  bind_tf_idf(word, author, n) |> 
  arrange(desc(tf_idf))

# Делаем то же самое для частей речи 
super_NOUN_counts <- rodina_noun  |> 
  count(word, sort = T) |> 
  ungroup()

author_NOUN_counts <- rodina_noun  |> 
  count(author, word, sort = T) |> 
  ungroup()

total_counts_NOUN <- author_NOUN_counts |> 
  group_by(author) |> 
  summarise(total = sum(n))

NOUN_tf <- author_NOUN_counts |> 
  left_join(total_counts_NOUN)|> 
  mutate(tf = round((n / total), 5))

author_NOUN_tfidf <- NOUN_tf |> 
  bind_tf_idf(word, author, n) |> 
  arrange(desc(tf_idf))

author_ADJ_counts <- rodina_adj  |> 
  count(author, word, sort = T) |> 
  ungroup()

total_counts_ADJ <- author_ADJ_counts |> 
  group_by(author) |> 
  summarise(total = sum(n))

ADJ_tf <- author_ADJ_counts |> 
  left_join(total_counts_ADJ)|> 
  mutate(tf = round((n / total), 5))

author_ADJ_tfidf <- ADJ_tf |> 
  bind_tf_idf(word, author, n) |> 
  arrange(desc(tf_idf))

author_VERB_counts <- rodina_verb  |> 
  count(author, word, sort = T) |> 
  ungroup()

total_counts_VERB <- author_VERB_counts |> 
  group_by(author) |> 
  summarise(total = sum(n))

VERB_tf <- author_VERB_counts |> 
  left_join(total_counts_VERB)|> 
  mutate(tf = round((n / total), 5))

author_VERB_tfidf <- VERB_tf |> 
  bind_tf_idf(word, author, n) |> 
  arrange(desc(tf_idf))

# Отбираем топ-16 авторов по количеству слов
top_authors <- author_ALL_tfidf |>
  count(author, sort = TRUE) |>
  slice_head(n = 16) |>
  pull(author)

# Фильтруем данные: только топ-авторы и топ-10 слов у каждого по tf-idf
filtered_data <- author_ADJ_tfidf |>
  filter(author %in% top_authors) |>
  arrange(desc(tf_idf)) |>
  group_by(author) |>
  slice_max(order_by = tf_idf, n = 10) |>
  ungroup() |>
  mutate(
    tf_idf = round(tf_idf, 3),
    # фиксируем порядок авторов по убыванию частоты
    author = factor(author, levels = top_authors)
  )



