mydataframe <- read.csv("E:\\Data Science\\Datafiniti_Amazon_Consumer_Reviews_of_Amazon_Products.csv", header = TRUE, sep = ",")
head(mydataframe)

install.packages("skimr")
library (skimr)
skim(mydataframe)
colnames(mydataframe)

install.packages("tidyverse")   
install.packages("tm")         
install.packages("stringr")     
library(tidyverse)
library(tm)
library(stringr)
clean_text <- tolower(mydataframe$reviews.text)                   
clean_text <- gsub("http\\S+\\s*", "", clean_text)        
clean_text <- gsub("[[:punct:]]", " ", clean_text)         
clean_text <- gsub("[0-9]+", " ", clean_text)              
clean_text <- gsub("\\s+", " ", clean_text)                
clean_text <- trimws(clean_text)                          
mydataframe$clean_text <- clean_text
head(mydataframe$clean_text, 10)

install.packages("tidyverse")
install.packages("tidytext")

library(tidyverse)
library(tidytext)
tokens <- mydataframe %>%
  select(reviews.text) %>%
  unnest_tokens(word, reviews.text)
head(tokens, 20)

install.packages(c("tidyverse", "tidytext"))
library(tidyverse)
library(tidytext)
reviews_tokens <- mydataframe %>%
  select(reviews.text) %>%
  unnest_tokens(word, reviews.text)
data("stop_words")
clean_reviews <- reviews_tokens %>%
  anti_join(stop_words, by = "word")
clean_text <- clean_reviews %>%
  group_by(row_number()) %>%  
  summarise(text = paste(word, collapse = " "))
head(clean_text, 3)

install.packages(c("SnowballC", "textstem"))
library(dplyr)
library(SnowballC)
library(textstem)
tokens <- tokens %>%
  mutate(
    stemmed = wordStem(word, language = "en"),   
    lemma   = lemmatize_words(word)              
  )
head(tokens)

install.packages("textclean")
library(textclean)
tokens$expanded <- replace_contraction(tokens$word)
head(tokens)

install.packages("hunspell")
library(hunspell)
miss_words <- c("speling", "annoing", "gud")
cat("\n7. Spell Checking:\n")
print(hunspell_check(miss_words))
print(hunspell_suggest(miss_words))

install.packages(c("tidyverse", "tidytext", "tm"))
library(tidyverse)
library(tidytext)
library(tm)

mydataframe <- mydataframe %>%
  mutate(review_id = row_number())
tidy_reviews <- mydataframe %>%
  select(review_id, clean_text) %>%
  unnest_tokens(word, clean_text)

data("stop_words")
tidy_reviews <- tidy_reviews %>%
  anti_join(stop_words, by = "word")

term_frequency <- tidy_reviews %>%
  count(review_id, word, sort = TRUE)

tf_idf <- term_frequency %>%
  bind_tf_idf(term = word, document = review_id, n = n)

tf_idf %>%
  arrange(desc(tf_idf)) %>%
  head(20)
tf_idf_matrix <- tf_idf %>%
  select(review_id, word, tf_idf) %>%
  pivot_wider(names_from = word, values_from = tf_idf, values_fill = 0)

head(tf_idf_matrix)

dtm_matrix <- tf_idf_matrix %>%
  select(-review_id) %>%
  as.matrix()

dtm_matrix <- scale(dtm_matrix)

set.seed(123)
k <- 3
kmeans_result <- kmeans(dtm_matrix, centers = k, nstart = 25)

clusters_kmeans <- table(kmeans_result$cluster)
print(clusters_kmeans)

mydataframe$cluster <- kmeans_result$cluster

clusters_kmeans <- table(kmeans_result$cluster)
print(clusters_kmeans)

dist_matrix <- dist(dtm_matrix, method = "euclidean")
hc <- hclust(dist_matrix, method = "ward.D2")

clusters_hc <- cutree(hc, k = 3)
print(table(clusters_hc))

plot(hc, labels = FALSE, hang = -1, main = "Hierarchical Clustering")
rect.hclust(hc, k = 3, border = "red")

library(tidyverse)

dtm_matrix <- tf_idf_matrix %>%
  select(-review_id) %>%
  as.matrix()
dtm_matrix_scaled <- scale(dtm_matrix)

set.seed(123)
pca_result <- prcomp(dtm_matrix_scaled, center = TRUE, scale. = TRUE)

dtm_pca <- pca_result$x[, 1:2]
head(dtm_pca)

install.packages(c("tidyverse", "tidytext"))
library(tidyverse)
library(tidytext)
clean_text <- tolower(mydataframe$reviews.text)
clean_text <- gsub("http\\S+\\s*", "", clean_text)
clean_text <- gsub("[[:punct:]]", " ", clean_text)
clean_text <- gsub("[0-9]+", " ", clean_text)
clean_text <- gsub("\\s+", " ", clean_text)
clean_text <- trimws(clean_text)
mydataframe$clean_text <- clean_text


data("stop_words")
tokens <- mydataframe %>%
  mutate(id = row_number()) %>%
  select(id, text = clean_text) %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word")


bing_lex <- get_sentiments("bing")

sentiment_scores <- tokens %>%
  inner_join(bing_lex, by = "word") %>%
  count(id, sentiment) %>%
  spread(sentiment, n, fill = 0) %>%
  mutate(sentiment_score = positive - negative)

review_sentiment <- mydataframe %>%
  mutate(id = row_number()) %>%
  left_join(sentiment_scores, by = "id") %>%
  mutate(sentiment_label = case_when(
    sentiment_score > 0 ~ "Good Review",
    sentiment_score < 0 ~ "Bad Review",
    TRUE ~ "Bad Review" 
  ))


good_comments <- review_sentiment %>%
  filter(sentiment_label == "Good Review") %>%
  select(reviews.text, sentiment_label)

bad_comments <- review_sentiment %>%
  filter(sentiment_label == "Bad Review") %>%
  select(reviews.text, sentiment_label)


head(good_comments, 10) 
head(bad_comments, 10) 




