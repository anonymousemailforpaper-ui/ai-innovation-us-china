### ============================================================
### 03. STM Sensitivity Analysis: K = 10, 11, 12
### Purpose: Reviewer request - Verify stability of K selection
### ============================================================

# --- Packages ---
library(readxl)
library(dplyr)
library(stringr)
library(readr)
library(stm)
library(quanteda)
library(tidyverse)
library(scales)


# ==============================================================
# 1. Data Loading & Preprocessing (identical to 02_)
# ==============================================================

news_data <- read_excel("data/news_data.xlsx", sheet = 1)

news_data <- news_data %>%
  mutate(Headline_Article = paste(Headline, Preprocessed_Article, sep = "\n"))

# --- Custom stopwords ---
custom_stopwords <- c(
  "year", "quarter", "thank", "chinadaily", "imgs", "syndigate", "iflytek", "ciie", "bri", "hksar",
  "zhongguancun", "hkpc", "aaif", "abaii", "abelardo", "absolument", "accedendo", "accettazione",
  "acclime", "acfm", "achelous", "acheter", "rasgon", "arya", "toshiya", "aaco", "ablated", "acepack",
  "achronix", "adcbd", "adesis", "adukay", "aeroptz", "aerox", "aesthetical", "punumber", "hoes",
  "aaem", "aamna", "aanuoluwapo", "ababneh", "abaidullah", "abaqus", "abascal", "abayomi", "abbaoui",
  "abbass", "sir", "bhanu", "aangestuurd", "aanpak", "aantrekkingskracht", "abakkus", "abhinandal",
  "nitin", "prostate", "abdalhamid", "catz", "abfalter", "maybe", "rouven", "aberrationally",
  "issued", "12leadlike", "inner", "abutting", "boerer", "brasseur", "sikhs", "abdurrahman", "ablimit",
  "acronishk", "abdool", "ablani", "abushady", "hemp", "buddhist", "aanbevelingen", "abakanowicz",
  "abgeschlossen", "abhisheka", "abiteboul", "abouhsira", "abrahamov", "abhey", "abnomalie",
  "abdelhamied", "abdeltif", "aehad", "aksano", "akzza", "abilitati", "aasta", "actigatetargeted", "seng",
  "addr", "adrean", "ahkh", "aidcs", "aifeng", "ajj", "abhinay", "abhisheik", "abibl", "abilio", "abos",
  "aiws", "alpinia", "aaf", "enmn", "and", "for", "hong", "kong"
)

clean_extra <- function(x) {
  is_char <- is.character(x)
  if (is_char) x <- str_split(x, "\\s+")
  
  x <- lapply(x, function(tok) {
    tok <- tok[!grepl("<[^>]+>", tok)]
    tok <- tok[!grepl("&[a-z]+;", tok)]
    tok <- tok[!grepl("[[:punct:]]", tok)]
    tok <- tok[!grepl("[0-9]", tok)]
    tok <- tok[!grepl("[\u4e00-\u9fff]", tok)]
    tok <- gsub("\\bdatum\\b", "data", tok)
    tok <- gsub("(\\b\\w+)(\\1\\b)", "\\1", tok)
    tok <- gsub("accurateintelligent", "accurate intelligent", tok)
    tok <- gsub("activationdeactivation", "activation deactivation", tok)
    tok <- gsub("instructioncache", "instruction cache", tok)
    if (length(tok) > 1) {
      indices <- which(tok[-length(tok)] == "hong" & tok[-1] == "kong")
      if (length(indices) > 0) {
        for (i in rev(indices)) {
          tok[i] <- "hongkong"
          tok <- tok[-(i + 1)]
        }
      }
    }
    tok <- tok[!tok %in% custom_stopwords]
    tok <- tok[nchar(tok) > 1]
    tok
  })
  
  if (is_char) x <- vapply(x, paste, collapse = " ", FUN.VALUE = character(1))
  x
}

news_data$Headline_Article <- clean_extra(news_data$Headline_Article)

# Corpus → DFM → STM conversion
corpus   <- corpus(news_data$Headline_Article, docvars = news_data)
toks     <- tokens(corpus)
dfm_news <- dfm(toks)
out      <- convert(dfm_news, to = "stm")


# ==============================================================
# 2. Load / Train Models: K = 10, 11, 12
# ==============================================================

# K = 11: Main model used in the paper
stm_k11 <- readRDS("models/stm_news_k11.rds")

# K = 10: Load pre-trained or train from scratch
# Option A: Load
stm_k10 <- readRDS("models/stm_news_k10.rds")

# Option B: Train
# set.seed(1234)
# stm_k10 <- stm(
#   documents = out$documents, vocab = out$vocab, data = out$meta,
#   K = 10, prevalence = ~ country, max.em.its = 75, verbose = TRUE
# )
# saveRDS(stm_k10, "models/stm_news_k10.rds")

# K = 12: Load pre-trained or train from scratch
# Option A: Load
stm_k12 <- readRDS("models/stm_news_k12.rds")

# Option B: Train
# set.seed(1234)
# stm_k12 <- stm(
#   documents = out$documents, vocab = out$vocab, data = out$meta,
#   K = 12, prevalence = ~ country, max.em.its = 75, verbose = TRUE
# )
# saveRDS(stm_k12, "models/stm_news_k12.rds")


# ==============================================================
# 3. Topic Word Comparison
# ==============================================================

cat("\n========== K=10 Topic Words ==========\n")
labelTopics(stm_k10, n = 10)

cat("\n========== K=11 Topic Words ==========\n")
labelTopics(stm_k11, n = 10)

cat("\n========== K=12 Topic Words ==========\n")
labelTopics(stm_k12, n = 10)


# ==============================================================
# 4. US vs CN Topic Difference Comparison
# ==============================================================

out$meta$country <- tolower(out$meta$country)

# Estimate effects for each K
prep_k10 <- estimateEffect(1:10 ~ country,
                           stmobj = stm_k10, metadata = out$meta,
                           documents = out$documents)

prep_k11 <- estimateEffect(1:11 ~ country,
                           stmobj = stm_k11, metadata = out$meta,
                           documents = out$documents)

prep_k12 <- estimateEffect(1:12 ~ country,
                           stmobj = stm_k12, metadata = out$meta,
                           documents = out$documents)

# --- Visualization: Side-by-side comparison ---
par(mfrow = c(1, 3), mar = c(5, 6, 3, 1))

plot(prep_k10, covariate = "country", topics = 1:10,
     method = "difference", cov.value1 = "us", cov.value2 = "cn",
     xlab = "US ← → CN", main = "K = 10",
     labeltype = "custom",
     custom.labels = paste0("T", 1:10))

plot(prep_k11, covariate = "country", topics = 1:11,
     method = "difference", cov.value1 = "us", cov.value2 = "cn",
     xlab = "US ← → CN", main = "K = 11",
     labeltype = "custom",
     custom.labels = paste0("T", 1:11))

plot(prep_k12, covariate = "country", topics = 1:12,
     method = "difference", cov.value1 = "us", cov.value2 = "cn",
     xlab = "US ← → CN", main = "K = 12",
     labeltype = "custom",
     custom.labels = paste0("T", 1:12))
