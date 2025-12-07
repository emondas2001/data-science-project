mydataframe <- read.csv("E:\\dn\\datascience\\Datafiniti_Amazon_Consumer_Reviews_of_Amazon_Products.csv", header = TRUE, sep = ",")
head(mydataframe)

install.packages("skimr")
library (skimr)
skim(mydataframe)
colnames(mydataframe)
#text clean
install.packages("tidyverse")   # for data manipulation
install.packages("tm")          # for text mining (stopwords, cleaning)
install.packages("stringr")     # for regex string cleaning

library(tidyverse)
library(tm)
library(stringr)
clean_text <- tolower(mydataframe$reviews.text)                    # lowercase
clean_text <- gsub("http\\S+\\s*", "", clean_text)         # remove URLs
clean_text <- gsub("[[:punct:]]", " ", clean_text)         # remove punctuation
clean_text <- gsub("[0-9]+", " ", clean_text)              # remove numbers
clean_text <- gsub("\\s+", " ", clean_text)                # remove extra spaces
clean_text <- trimws(clean_text)                           # trim spaces
mydataframe$clean_text <- clean_text
head(mydataframe$clean_text, 10)
#token
install.packages("tidyverse")
install.packages("tidytext")

library(tidyverse)
library(tidytext)
tokens <- mydataframe %>%
  select(reviews.text) %>%
  unnest_tokens(word, reviews.text)
head(tokens, 20)
#Stop Words 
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
  group_by(row_number()) %>%   # if no review_id column is available
  summarise(text = paste(word, collapse = " "))
head(clean_text, 3)
#Stemming and Lemmatization
install.packages(c("SnowballC", "textstem"))
library(dplyr)
library(SnowballC)
library(textstem)
tokens <- tokens %>%
  mutate(
    stemmed = wordStem(word, language = "en"),   # Stemming
    lemma   = lemmatize_words(word)              # Lemmatization
  )
head(tokens)
#Handling Contractions
install.packages("textclean")
library(textclean)
tokens$expanded <- replace_contraction(tokens$word)
head(tokens)
#Spell Checking
install.packages("hunspell")
library(hunspell)
miss_words <- c("speling", "annoing", "gud")
cat("\n7. Spell Checking:\n")
print(hunspell_check(miss_words))
print(hunspell_suggest(miss_words))
#tf/idf
library(tidyverse)
library(tidytext)

tf_idf_result <- mydataframe %>%
  select(`reviews.text`) %>%
  rename(text = `reviews.text`) %>%
  filter(!is.na(text) & text != "") %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") %>%
  count(word, sort = TRUE) %>%
  bind_tf_idf(word, document = word, n) %>%   # use word itself as "document" placeholder
  arrange(desc(tf_idf))

head(tf_idf_result, 10)


















