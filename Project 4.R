rm(list=ls())
# Install necessary packages if not already installed
#install.packages(c("wordcloud","textstem", "tm", "dplyr", "readr", "tidytext", "ggplot2", "wordcloud", "RColorBrewer", "topicmodels", "LDAvis", "servr"))

setwd("C:\\Users\\lmont\\Downloads\\dati\\dati")

# Load the necessary libraries
library(textstem)
library(tm)
library(dplyr)
library(readr)
library(tidytext)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)
library(topicmodels)
library(LDAvis)
library(servr)
library(tidyr)

source("ldavis_function.R")



# Set working directory and load the datasets
info <- read.csv("INFO.csv", sep = "|")
abstracts <- read.csv("ABSTRACT.csv", sep = "|")
abstracts$appln_id <- as.numeric(abstracts$appln_id)





# Merge datasets
# Assuming you want to join on a common column 'appln_id'
merged_data <- inner_join(info, abstracts, by = "appln_id")

txt<- merged_data$appln_abstract

str(txt)

# Text cleaning and tokenization
merged_data$appln_abstract <- tolower(merged_data$appln_abstract)
merged_data$appln_abstract <- removePunctuation(merged_data$appln_abstract)
merged_data$appln_abstract <- removeNumbers(merged_data$appln_abstract)
merged_data$appln_abstract <- removeWords(merged_data$appln_abstract, stopwords("en")) # Assuming abstracts are in English
merged_data$appln_abstract <- stripWhitespace(merged_data$appln_abstract)

# Funzione per mantenere solo le parole specificate
keep_selected_words <- function(phrase, keep_words) {
  words <- unlist(strsplit(phrase, "\\s+"))
  filtered_words <- words[words %in% keep_words]
  paste(filtered_words, collapse = " ")
}

words_to_keep <- read.csv("Final_Filtered_Words (1).csv")

# Applica la funzione a ogni frase nel vettore di frasi
filtered_phrases <- sapply(merged_data$appln_abstract, keep_selected_words, words_to_keep$parole)
merged_data$appln_abstract <- filtered_phrases

str(merged_data)

corpus<- Corpus(VectorSource(merged_data$appln_abstract))
corpus  <- tm_map(corpus , removeWords, c("one", "two", "said", "least", "means", "first", "second", "mean", "2", "end", "less", "comprises"))



# Tokenize the text and lemmatize

tidy_abstracts <- merged_data %>%
  unnest_tokens(word, appln_abstract) %>%
  mutate(word = lemmatize_words(word))

# Calculate term frequency
term_frequency <- tidy_abstracts %>%
  count(word, sort = TRUE)

# Calculate the frequency distribution
quantiles <- quantile(term_frequency$n, probs = c(0.01, 0.99))


# Filter terms with frequency between 2% and 98% quantiles
filtered_terms <- term_frequency %>%
  filter(n >= quantiles[1] & n <= quantiles[2])



# Filter abstracts based on filtered terms
filtered_abstracts <- tidy_abstracts %>%
  filter(word %in% filtered_terms$word) %>%
  group_by(appln_id) %>%
  summarize(appln_abstract = paste(unique(word), collapse = " "))



############################# GRAFICI ###########



library(reshape2)

wordcount <- colSums(as.matrix(dtm1))
topten <- head(sort(wordcount, decreasing=TRUE), 10)
#plot topten
dfplot <- as.data.frame(melt(topten))
dfplot$word <- dimnames(dfplot)[[1]]


fig <- ggplot(dfplot, aes(x=word, y=value)) + geom_bar(stat="identity")
fig <- fig + xlab("Word in Corpus")
fig <- fig + ylab("Count")
print(fig)

#let's order them

dfplot$word <- factor(dfplot$word,
                      levels=dfplot$word[order(dfplot$value,
                                               decreasing=TRUE)])


fig <- ggplot(dfplot, aes(x=word, y=value)) + geom_bar(stat="identity")
fig <- fig + xlab("Word in Corpus")
fig <- fig + ylab("Count")
print(fig)




# Create a document-term matrix


corpus<- Corpus(VectorSource(merged_data$appln_abstract))  
dtm1 <- DocumentTermMatrix(corpus)

dtm1<-removeSparseTerms(dtm1, 0.99)

# Remove empty rows
dtm1 <- dtm1[slam::row_sums(dtm1) > 0, ]



set.seed(1234)
if(F){wordcloud(words = names(wordcount), freq = wordcount, min.freq = 1,
                max.words = 200, random.order = FALSE, rot.per = 0.35, 
                colors = brewer.pal(8, "Set3"))}



str(dtm1)



# Number of topics
num_topics <- 9 # Adjust this number as needed based on the dataset and exploratory analysis

# Apply LDA
lda_model <- LDA(dtm1, num_topics, method = "Gibbs",control = list(iter = 100, seed = 33))

summary(lda_model)


library(LDAvis)
serVis(topicmodels2LDAvis(lda_model))

#################################
###############################
ap_lda<-lda_model
ap_topics <- tidy(ap_lda, matrix = "beta")
documents <- tidy(ap_lda, matrix = "gamma")
documents_wide <- documents %>% spread(topic, gamma)
documents_wide <- documents_wide[order(as.integer(documents_wide$document)),] 

documents_wide$max <- apply(documents_wide[2:10], 1, which.max)



library(ggplot2)


top_terms <- ap_topics  %>% # take the topics data frame and..
  group_by(topic) %>% # treat each topic as a different group
  top_n(10, beta) %>% # get the top 10 most informative words
  ungroup() %>% # ungroup
  arrange(topic, -beta) # 

ap_top_terms <- ap_topics %>%
  group_by(topic) %>%
  top_n(10, beta) %>%
  ungroup() %>%
  arrange(topic, -beta)


ap_top_terms %>%
  mutate(term = reorder(term, beta)) %>%
  ggplot(aes(term, beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +
  coord_flip()


#####similarity among topics
library(reshape2)

library(Radviz)
matrix <- as.matrix(documents_wide[,2:10])
similarity<- cosine(matrix)


data_similarity<- melt(similarity)
data_similarity$value <- round(data_similarity$value, 2)

nomi_conversione <- c("ing. mecc.", "robot", "meccanica", "materiali", "Processi chimici", "idraulica" ,"Informatica", "elettronica", "disturbo")
mat_conv <- data.frame(id = 1:9, nome = nomi_conversione)
str(mat_conv)
str(data_similarity)
data_similarity <- inner_join(data_similarity, mat_conv, by = c("Var1" = "id"))
colnames(data_similarity)[4] <- "nomi_1"
data_similarity <- inner_join(data_similarity, mat_conv, by = c("Var2" = "id"))
colnames(data_similarity)[5] <- "nomi_2"


ggplot(data_similarity, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  geom_text(aes(label = value), size = 3, col = "white") +  # Aggiungi i valori come etichette di testo
  scale_x_continuous(breaks = 1:9, labels = unique(data_similarity$nomi_1)) +  # Imposta i nomi delle colonne sugli assi
  scale_y_continuous(breaks = 1:9, labels = unique(data_similarity$nomi_2)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +  # Ruota le etichette dell'asse x
  labs(x = "Topic", y = "Topic", fill = "Valore", title = "Cosine Similarity")










######################### Zipf's law visualization ##########################


word_count <- as.data.frame(wordcount)
word_count[,2]<- rownames(word_count)
# Data frame containing words and their frequency 
colnames(word_count) <- c("count", "word")
word_count <- word_count[order(-word_count$count),]
alpha <- 0.55  # Change it needed, for different form of zipf
word_count <- word_count %>%
  mutate(word = factor(word, levels = word),
         rank = row_number(),
         zipfs_freq = ifelse(rank == 1, count, dplyr::first(count) / rank^alpha))

ggplot(word_count, aes(x = rank, y = count)) + 
  geom_point(aes(color = "observed")) +
  theme_bw() + 
  geom_point(aes(y = zipfs_freq, color = "theoretical")) +
  labs(x = "rank", y = "count", title = "Zipf's law visualization") +
  scale_colour_manual(name = "Word count", values=c("theoretical" = "red", "observed" = "black")) +
  theme(legend.position = "top")


ggplot(word_count, aes(x = rank, y = log(count))) + 
  geom_point(aes(color = "observed")) +
  theme_bw() + 
  geom_point(aes(y = log(zipfs_freq), color = "theoretical")) +
  labs(x = "rank", y = "log count", title = "Zipf's law visualization") +
  scale_colour_manual(name = "Word count", values=c("theoretical" = "red", "observed" = "black")) +
  theme(legend.position = "top")






########################### EVOLUTION OVER TIME ###########################

colnames(merged_data)
merged_data <- merged_data[, c("appln_abstract", "earliest_publn_year", "appln_id")]

md_1 <- merged_data %>% filter(earliest_publn_year < 1990 & earliest_publn_year > 1979)
md_2 <- merged_data %>% filter(earliest_publn_year < 2000 & earliest_publn_year > 1989)
md_3 <- merged_data %>% filter(earliest_publn_year < 2010 & earliest_publn_year > 2000)
md_4 <- merged_data %>% filter(earliest_publn_year > 2009)



############################# 1980 ##############

tidy_abstracts <- md_1 %>%
  unnest_tokens(word, appln_abstract) %>%
  mutate(word = lemmatize_words(word))

# Calculate term frequency
term_frequency <- tidy_abstracts %>%
  count(word, sort = TRUE)



# Filter abstracts based on filtered terms
filtered_abstracts <- tidy_abstracts %>%
  filter(word %in% term_frequency$word) %>%
  group_by(appln_id) %>%
  summarize(appln_abstract = paste(unique(word), collapse = " "))





corpus<- Corpus(VectorSource(filtered_abstracts$appln_abstract))
corpus  <- tm_map(corpus , removeWords, c("one", "two", "said", "least", "means", "first", "second", "mean", "2", "end", "less", "comprises"))

dtm1 <- DocumentTermMatrix(corpus)
# Remove empty rows
dtm1<-removeSparseTerms(dtm1, 0.99)
dtm1 <- dtm1[slam::row_sums(dtm1) > 0, ]

# Number of topics
num_topics <- 7 # Adjust this number as needed based on the dataset and exploratory analysis

# Apply LDA
lda_model_1 <- LDA(dtm1, num_topics, method = "Gibbs",control = list(iter = 100, seed = 33))

library(LDAvis)
serVis(topicmodels2LDAvis(lda_model_1))


ap_lda<-lda_model_1
ap_topics <- tidy(ap_lda, matrix = "beta")
documents <- tidy(ap_lda, matrix = "gamma")
documents_wide <- documents %>% spread(topic, gamma)
documents_wide <- documents_wide[order(as.integer(documents_wide$document)),] 

documents_wide$max <- apply(documents_wide[2:8], 1, which.max)



library(ggplot2)


top_terms <- ap_topics  %>% # take the topics data frame and..
  group_by(topic) %>% # treat each topic as a different group
  top_n(10, beta) %>% # get the top 10 most informative words
  ungroup() %>% # ungroup
  arrange(topic, -beta) # 

ap_top_terms <- ap_topics %>%
  group_by(topic) %>%
  top_n(10, beta) %>%
  ungroup() %>%
  arrange(topic, -beta)


ap_top_terms %>%
  mutate(term = reorder(term, beta)) %>%
  ggplot(aes(term, beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +   #facet_wrap serve to print many graph on the same
  coord_flip()


############################# 1990 ##############


tidy_abstracts <- md_2 %>%
  unnest_tokens(word, appln_abstract) %>%
  mutate(word = lemmatize_words(word))

# Calculate term frequency
term_frequency <- tidy_abstracts %>%
  count(word, sort = TRUE)

# Calculate the frequency distribution
quantiles <- quantile(term_frequency$n, probs = c(0.01, 0.99))


# Filter terms with frequency between 2% and 98% quantiles
filtered_terms <- term_frequency %>%
  filter(n >= quantiles[1] & n <= quantiles[2])



# Filter abstracts based on filtered terms
filtered_abstracts <- tidy_abstracts %>%
  filter(word %in% term_frequency$word) %>%
  group_by(appln_id) %>%
  summarize(appln_abstract = paste(unique(word), collapse = " "))


corpus<- Corpus(VectorSource(filtered_abstracts$appln_abstract))
corpus  <- tm_map(corpus , removeWords, c("one", "two", "said", "least", "means", "first", "second", "mean", "2", "end", "less", "comprises"))

dtm1 <- DocumentTermMatrix(corpus)
# Remove empty rows
dtm1<-removeSparseTerms(dtm1, 0.99)
dtm1 <- dtm1[slam::row_sums(dtm1) > 0, ]

# Number of topics
num_topics <- 7 # Adjust this number as needed based on the dataset and exploratory analysis

# Apply LDA
lda_model_2 <- LDA(dtm1, num_topics, method = "Gibbs",control = list(iter = 100, seed = 33))

library(LDAvis)
serVis(topicmodels2LDAvis(lda_model_2))

ap_lda<-lda_model_2
ap_topics <- tidy(ap_lda, matrix = "beta")
documents <- tidy(ap_lda, matrix = "gamma")
documents_wide <- documents %>% spread(topic, gamma)
documents_wide <- documents_wide[order(as.integer(documents_wide$document)),] 

documents_wide$max <- apply(documents_wide[2:8], 1, which.max)



library(ggplot2)


top_terms <- ap_topics  %>% # take the topics data frame and..
  group_by(topic) %>% # treat each topic as a different group
  top_n(10, beta) %>% # get the top 10 most informative words
  ungroup() %>% # ungroup
  arrange(topic, -beta) # 

ap_top_terms <- ap_topics %>%
  group_by(topic) %>%
  top_n(10, beta) %>%
  ungroup() %>%
  arrange(topic, -beta)


ap_top_terms %>%
  mutate(term = reorder(term, beta)) %>%
  ggplot(aes(term, beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +   #facet_wrap serve to print many graph on the same
  coord_flip()



####################################### 2000'S ##############


tidy_abstracts <- md_3 %>%
  unnest_tokens(word, appln_abstract) %>%
  mutate(word = lemmatize_words(word))

# Calculate term frequency
term_frequency <- tidy_abstracts %>%
  count(word, sort = TRUE)

# Calculate the frequency distribution
quantiles <- quantile(term_frequency$n, probs = c(0.01, 0.99))


# Filter terms with frequency between 2% and 98% quantiles
filtered_terms <- term_frequency %>%
  filter(n >= quantiles[1] & n <= quantiles[2])



# Filter abstracts based on filtered terms
filtered_abstracts <- tidy_abstracts %>%
  filter(word %in% term_frequency$word) %>%
  group_by(appln_id) %>%
  summarize(appln_abstract = paste(unique(word), collapse = " "))


corpus<- Corpus(VectorSource(filtered_abstracts$appln_abstract))
corpus  <- tm_map(corpus , removeWords, c("one", "two", "said", "least", "means", "first", "second", "mean", "2", "end", "less", "comprises"))

dtm1 <- DocumentTermMatrix(corpus)
# Remove empty rows
dtm1<-removeSparseTerms(dtm1, 0.99)
dtm1 <- dtm1[slam::row_sums(dtm1) > 0, ]

# Number of topics
num_topics <- 7 # Adjust this number as needed based on the dataset and exploratory analysis

# Apply LDA
lda_model_3 <- LDA(dtm1, num_topics, method = "Gibbs",control = list(iter = 100, seed = 33))

library(LDAvis)
serVis(topicmodels2LDAvis(lda_model_3))


ap_lda<-lda_model_3
ap_topics <- tidy(ap_lda, matrix = "beta")
documents <- tidy(ap_lda, matrix = "gamma")
documents_wide <- documents %>% spread(topic, gamma)
documents_wide <- documents_wide[order(as.integer(documents_wide$document)),] 

documents_wide$max <- apply(documents_wide[2:8], 1, which.max)



library(ggplot2)


top_terms <- ap_topics  %>% # take the topics data frame and..
  group_by(topic) %>% # treat each topic as a different group
  top_n(10, beta) %>% # get the top 10 most informative words
  ungroup() %>% # ungroup
  arrange(topic, -beta) # 

ap_top_terms <- ap_topics %>%
  group_by(topic) %>%
  top_n(10, beta) %>%
  ungroup() %>%
  arrange(topic, -beta)


ap_top_terms %>%
  mutate(term = reorder(term, beta)) %>%
  ggplot(aes(term, beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +   #facet_wrap serve to print many graph on the same
  coord_flip()


####################################### 2010'S ##############


tidy_abstracts <- md_4 %>%
  unnest_tokens(word, appln_abstract) %>%
  mutate(word = lemmatize_words(word))

# Calculate term frequency
term_frequency <- tidy_abstracts %>%
  count(word, sort = TRUE)

# Calculate the frequency distribution
quantiles <- quantile(term_frequency$n, probs = c(0.01, 0.99))


# Filter terms with frequency between 2% and 98% quantiles
filtered_terms <- term_frequency %>%
  filter(n >= quantiles[1] & n <= quantiles[2])



# Filter abstracts based on filtered terms
filtered_abstracts <- tidy_abstracts %>%
  filter(word %in% term_frequency$word) %>%
  group_by(appln_id) %>%
  summarize(appln_abstract = paste(unique(word), collapse = " "))


corpus<- Corpus(VectorSource(filtered_abstracts$appln_abstract))
corpus  <- tm_map(corpus , removeWords, c("one", "two", "said", "least", "means", "first", "second", "mean", "2", "end", "less", "comprises"))

dtm1 <- DocumentTermMatrix(corpus)
# Remove empty rows
dtm1<-removeSparseTerms(dtm1, 0.99)
dtm1 <- dtm1[slam::row_sums(dtm1) > 0, ]


# Number of topics
num_topics <- 7 # Adjust this number as needed based on the dataset and exploratory analysis

# Apply LDA
lda_model_4 <- LDA(dtm1, num_topics, method = "Gibbs",control = list(iter = 100, seed = 33))

library(LDAvis)
serVis(topicmodels2LDAvis(lda_model_4))


ap_lda<-lda_model_4
ap_topics <- tidy(ap_lda, matrix = "beta")
documents <- tidy(ap_lda, matrix = "gamma")
documents_wide <- documents %>% spread(topic, gamma)
documents_wide <- documents_wide[order(as.integer(documents_wide$document)),] 

documents_wide$max <- apply(documents_wide[2:8], 1, which.max)



library(ggplot2)


top_terms <- ap_topics  %>% # take the topics data frame and..
  group_by(topic) %>% # treat each topic as a different group
  top_n(20, beta) %>% # get the top 10 most informative words
  ungroup() %>% # ungroup
  arrange(topic, -beta) # 

ap_top_terms <- ap_topics %>%
  group_by(topic) %>%
  top_n(20, beta) %>%
  ungroup() %>%
  arrange(topic, -beta)


ap_top_terms %>%
  mutate(term = reorder(term, beta)) %>%
  ggplot(aes(term, beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +   #facet_wrap serve to print many graph on the same
  coord_flip()
