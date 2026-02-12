#Week 6 Tutorial
#IDS 570 Text as Data


#packages
library(dplyr)
library(tidyr)
library(stringr)
library(tidytext)
library(tibble)
library(readr) 
library(tidyr) 
library(tidyverse)
library(ggplot2)

#load data
raw_text <- read_file("texts/wealth.txt")

texts <- tibble(
  doc_title = "wealth.txt",
  text = raw_text
)

texts

#tokenize text
tokens <- texts %>%
    unnest_tokens(word, text) %>%
    group_by(doc_title) %>%
    mutate(token_id = row_number()) %>%
    ungroup()

#looking at tokens df
tokens %>% slice(1:20)

#selecting an anchor

anchor <- "labor"
window_size <- 5

#check how many anchor words are in the text
tokens %>% filter(word == anchor) %>% count()

#finding where the anchor tokens are so we can find the windows around them
anchor_hits <- tokens %>%
    filter(word == anchor) %>%
    select(doc_title, anchor_id = token_id) # organize by location of anchor position

#viewing resulting df
anchor_hits

#Building the window table

#Each row in 'windows' will be ONE token that appears near ONE anchor occurrence.

windows <- anchor_hits %>%
    #join each anchor occurrence to all tokens in same document
    #this is a many to many join because one anchor hit matches many tokens
    left_join(tokens, by = "doc_title", relationship = "many-to-many") %>%

    #Compute how far each token is from the anchor.
    #Negative distance is to the left of anchor, positive is to the right
    mutate(distance = token_id - anchor_id) %>%

    #keep only tokens within the window size of 5 tokens
    filter(abs(distance) <= window_size) %>%

    #Remove the anchor word itself (distance 0) so we only keep the context words
    filter(distance != 0) %>%

    mutate(
        window_id = paste0(doc_title, "_", anchor_id),
        anchor_word = anchor
    ) %>%

    #keeping only a few columns
    select(
        doc_title,
        window_id,
        anchor_word,
        anchor_id,
        token_id,
        distance,
        word
    )

windows %>% 
    arrange(anchor_id, distance) %>%
    slice(1:20)

#collapse all context window rows into a single ranked list
#this measures how many times any given word appears within
#window size tokens of the anchor across the whole document

cooc <- windows %>%
    count(word, sort = TRUE, name = "cooc_n")

cooc

#cooc_n can be viewed as a tally of contextual proximity
#but it does not tell you whether a word is important
#it just tells you if a word appears frequently or not near the anchor

#Compute overall word frequencies in the document P(w) and P(a)
total_tokens <- nrow(tokens)

word_freq <- tokens %>%
    count(word, name = "word_n") %>%
    mutate(p_word = word_n / total_tokens)

word_freq

#we now get anchor frequency and probability
anchor_stats <- word_freq %>%
    filter(word == anchor) %>%
    transmute(anchor_n = word_n, p_anchor = p_word)

anchor_stats

#numbers appear a lot because Adam Smith uses a lot of numbers

#calculating P(w,a)
total_window_tokens <- nrow(windows)

p_w_given_windows <- windows %>%
    count(word, name="cooc_n") %>%
    mutate(p_word_in_windows = cooc_n/total_window_tokens)

p_w_given_windows

#This is effectively P(w|in anchor windows), which is proportional to P(w,a) for our purposes

#next we join baseline frequencies and compute PMI

pmi_tbl <- p_w_given_windows %>%
    left_join(word_freq, by = "word") %>%
    mutate(
        pmi = log2(p_word_in_windows/(p_word * anchor_stats$p_anchor))
    ) %>%
    arrange(desc(pmi))

pmi_tbl

#we do have to worry about rare words
#PMI can become misleadingly large when cooc_n is very small
#(when a word appears once in a window)
#a standard practice is to filter by minimum co-occurrence count

pmi_tbl_filtered <- pmi_tbl %>%
    filter(cooc_n >= 3) %>%
    arrange(desc(pmi))

pmi_tbl_filtered

cooc %>%
  slice_max(cooc_n, n = 15) %>%
  mutate(word = reorder(word, cooc_n)) %>%
  ggplot(aes(x = cooc_n, y = word)) +
  geom_col() +
  labs(
    title = str_glue("Top co-occurring words within ±{window_size} of '{anchor}'"),
    x = "Co-occurrence count",
    y = NULL
  )

pmi_tbl_filtered %>%
  slice_max(pmi, n = 15) %>%
  mutate(word = reorder(word, pmi)) %>%
  ggplot(aes(x = pmi, y = word)) +
  geom_col() +
  labs(
    title = str_glue("Top PMI-associated words near '{anchor}' (cooc_n ≥ 3)"),
    x = "PMI (log2 scale)",
    y = NULL
  )

