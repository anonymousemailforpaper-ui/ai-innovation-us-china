### ============================================================
### 01. Patent STM Topic Modeling Analysis
### ============================================================

# --- Packages ---
library(readxl)
library(writexl)
library(dplyr)
library(tidyr)
library(tidyverse)
library(tidytext)
library(stringr)
library(lubridate)
library(scales)
library(stm)
library(quanteda)
library(igraph)
library(ggraph)


# ==============================================================
# 1. Data Loading & Preprocessing
# ==============================================================

patent <- read_excel("data/combined_vadjadv_cleaned.xlsx", sheet = 1)

patent <- patent %>%
  mutate(Title_Abstract = paste(Title, Preprocessed_Abstract, sep = " "))

# Extract country code from Publication Number
patent$country <- substr(patent$`Publication Number`, 1, 2)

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
          tok[i] <- "hong kong"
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

patent$Title_Abstract <- clean_extra(patent$Title_Abstract)


# ==============================================================
# 2. Filter: Post-2010 Patents
# ==============================================================

patent$`Publication Date` <- as.Date(patent$`Publication Date`)
patent <- patent[patent$`Publication Date` >= as.Date("2010-01-01"), ]

# Alternatively, load the pre-filtered file directly:
# patent <- read_excel("data/patent_after_2010.xlsx", sheet = 1)


# ==============================================================
# 3. EDA: US vs CN Patent Share
# ==============================================================

# Country-level patent counts
country_counts <- patent %>%
  count(country, name = "count") %>%
  arrange(desc(count))
print(country_counts)

# Yearly share of US and CN
time_series_data <- patent %>%
  mutate(year = year(`Publication Date`)) %>%
  group_by(year, country) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(year) %>%
  mutate(total = sum(count),
         proportion = count / total * 100) %>%
  filter(country %in% c("US", "CN")) %>%
  ungroup()

# Plot: Share (%)
ggplot(time_series_data, aes(x = year, y = proportion, color = country, group = country)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("US" = "#0066CC", "CN" = "#CC0000")) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(x = "Year", y = "Share (%)", color = "Country") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Plot: Absolute count
ggplot(time_series_data, aes(x = year, y = count, color = country, group = country)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("US" = "#0066CC", "CN" = "#CC0000")) +
  scale_y_continuous(labels = label_comma()) +
  labs(x = "Year", y = "Number of Patents", color = "Country") +
  theme_minimal() +
  theme(legend.position = "bottom")

write_csv(
  time_series_data %>% select(year, country, count, proportion),
  "output/us_cn_patent_timeseries.csv"
)


# ==============================================================
# 4. STM: Corpus & DFM
# ==============================================================

corpus   <- corpus(patent$Title_Abstract, docvars = patent)
toks     <- tokens(corpus)
dfm_pat  <- dfm(toks)
out      <- convert(dfm_pat, to = "stm")


# ==============================================================
# 5. Topic Number Selection (searchK)
# ==============================================================

# WARNING: This step is computationally expensive.
# k_result <- searchK(
#   documents = out$documents,
#   vocab     = out$vocab,
#   data      = out$meta,
#   K         = 5:15,
#   prevalence = ~ country,
#   max.em.its = 75,
#   verbose    = TRUE
# )
# plot(k_result)


# ==============================================================
# 6. STM Model (K = 8)
# ==============================================================

# Option A: Load pre-trained model
stm_model <- readRDS("models/stm_patent_k8.rds")

# Option B: Train from scratch
# stm_model <- stm(
#   documents  = out$documents,
#   vocab      = out$vocab,
#   data       = out$meta,
#   K          = 8,
#   prevalence = ~ country,
#   max.em.its = 75,
#   verbose    = TRUE
# )
# saveRDS(stm_model, "models/stm_patent_k8.rds")


# ==============================================================
# 7. Topic Labels
# ==============================================================

labelTopics(stm_model, n = 10)

topic_titles_en <- c(
  "T1", "T2", "T3", "T4",
  "T5", "T6", "T7", "T8"
)


# ==============================================================
# 8. Topic Prevalence by Country (Barplot)
# ==============================================================

theta_df <- as_tibble(stm_model$theta) %>%
  mutate(doc_id = row_number()) %>%
  bind_cols(select(out$meta, country)) %>%
  pivot_longer(cols = starts_with("V"),
               names_to  = "topic",
               values_to = "gamma") %>%
  mutate(topic = as.integer(str_remove(topic, "V")))

country_topic <- theta_df %>%
  group_by(country, topic) %>%
  summarise(mean_gamma = mean(gamma), .groups = "drop")

ggplot(country_topic,
       aes(x = factor(topic), y = mean_gamma, fill = country)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = percent_format()) +
  labs(x = "Topic", y = "Average Prevalence (γ)",
       title = "Topic Prevalence by Country") +
  theme_minimal()


# ==============================================================
# 9. Dominant Topic Distribution
# ==============================================================

doc_dominant_topic <- theta_df %>%
  group_by(doc_id) %>%
  slice_max(gamma, n = 1, with_ties = FALSE) %>%
  ungroup()

topic_distribution <- doc_dominant_topic %>%
  count(country, topic, name = "n_docs")

total_docs_by_country <- doc_dominant_topic %>%
  count(country, name = "total_docs")

topic_table <- topic_distribution %>%
  left_join(total_docs_by_country, by = "country") %>%
  mutate(percentage = round(100 * n_docs / total_docs, 1)) %>%
  select(country, topic, n_docs, percentage) %>%
  arrange(topic, country)

write_csv(topic_table, "output/patent_topic_distribution_by_country.csv")

# Overall topic distribution
topic_overall <- topic_table %>%
  group_by(topic) %>%
  summarise(total_docs = sum(n_docs)) %>%
  mutate(percentage = round(100 * total_docs / sum(total_docs), 1))

write_csv(topic_overall, "output/patent_topic_distribution_overall.csv")

# Document count bar chart
ggplot(topic_table, aes(x = factor(topic), y = n_docs, fill = country)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  geom_text(aes(label = comma(n_docs)),
            position = position_dodge(width = 0.7),
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("CN" = "#CC0000", "US" = "#0066CC")) +
  scale_y_continuous(labels = label_comma(),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Topic", y = "Number of Documents", fill = "Country") +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(),
        legend.position = "bottom")


# ==============================================================
# 10. US vs CN Topic Difference (estimateEffect)
# ==============================================================

out$meta$country <- tolower(out$meta$country)

prep_effect <- estimateEffect(1:8 ~ country,
                              stmobj    = stm_model,
                              metadata  = out$meta,
                              documents = out$documents)

summary(prep_effect, topics = 1:8)

par(mar = c(5, 12, 2, 1))
plot(prep_effect,
     covariate     = "country",
     topics        = 1:8,
     method        = "difference",
     cov.value1    = "us",
     cov.value2    = "cn",
     xlab          = "Topic Distribution Differences Between the China and U.S.",
     labeltype     = "custom",
     custom.labels = topic_titles_en)


# ==============================================================
# 11. Topic Correlation Network
# ==============================================================

tc       <- topicCorr(stm_model)
corr_mat <- tc$cor
adj_mask <- tc$posadj

corr_mat[adj_mask == 0] <- 0
diag(corr_mat)          <- 0

rownames(corr_mat) <- paste0("T", seq_len(nrow(corr_mat)))
colnames(corr_mat) <- rownames(corr_mat)

g <- graph_from_adjacency_matrix(corr_mat,
                                 mode     = "undirected",
                                 weighted = TRUE,
                                 diag     = FALSE)
g <- delete_vertices(g, degree(g) == 0)

ggraph(g, layout = "fr") +
  geom_edge_link(aes(width = weight), colour = "grey70", alpha = .8) +
  geom_node_point(size = 5, colour = "steelblue") +
  geom_node_text(aes(label = name), repel = TRUE, size = 3) +
  theme_void() +
  labs(title = "Topic Correlation Network (p < 0.05)")


# ==============================================================
# 12. Topic Trends Over Time
# ==============================================================

out$meta$date <- as.Date(patent$`Publication Date`)

theta_df <- as_tibble(stm_model$theta) %>%
  mutate(date   = out$meta$date,
         doc_id = row_number()) %>%
  pivot_longer(cols = starts_with("V"),
               names_to  = "topic",
               values_to = "gamma") %>%
  mutate(topic = as.integer(str_remove(topic, "V")))

topic_trend_year <- theta_df %>%
  mutate(year = year(date)) %>%
  group_by(topic, year) %>%
  summarise(avg_gamma = mean(gamma, na.rm = TRUE), .groups = "drop") %>%
  mutate(topic_lab = topic_titles_en[topic])

# Individual topic panels
ggplot(topic_trend_year, aes(x = year, y = avg_gamma)) +
  geom_line(color = "steelblue", size = 1) +
  facet_wrap(~ topic_lab, scales = "free_y") +
  labs(x = "Year", y = "Average Topic Proportion (γ)",
       title = "Topic Trends Over Time") +
  scale_y_continuous(labels = percent_format()) +
  theme_minimal()

# All topics combined
ggplot(topic_trend_year, aes(x = year, y = avg_gamma, color = topic_lab)) +
  geom_line(size = 1) +
  labs(title = "Yearly Average Proportion Change of All Topics",
       x = "Year", y = "Average Topic Prevalence", color = "Topic") +
  scale_y_continuous(labels = percent_format()) +
  scale_x_continuous(breaks = seq(min(topic_trend_year$year, na.rm = TRUE),
                                  max(topic_trend_year$year, na.rm = TRUE), by = 2)) +
  theme_minimal() +
  theme(legend.position = "bottom")


# ==============================================================
# 13. Dominant Topic Document Count by Year
# ==============================================================

doc_dominant <- as_tibble(stm_model$theta) %>%
  mutate(
    doc_id  = row_number(),
    date    = as.Date(patent$`Publication Date`[1:nrow(stm_model$theta)]),
    country = out$meta$country[1:nrow(stm_model$theta)]
  ) %>%
  pivot_longer(cols = starts_with("V"),
               names_to  = "topic",
               values_to = "gamma") %>%
  mutate(topic = as.integer(str_remove(topic, "V"))) %>%
  group_by(doc_id) %>%
  slice_max(gamma, n = 1, with_ties = FALSE) %>%
  ungroup()

topic_doc_count_year <- doc_dominant %>%
  mutate(year = year(date)) %>%
  group_by(year, topic) %>%
  summarise(doc_count = n(),
            avg_probability = mean(gamma),
            .groups = "drop") %>%
  mutate(topic_lab = topic_titles_en[topic])

yearly_total <- doc_dominant %>%
  mutate(year = year(date)) %>%
  group_by(year) %>%
  summarise(total_docs = n(), .groups = "drop")

topic_doc_analysis <- topic_doc_count_year %>%
  left_join(yearly_total, by = "year") %>%
  mutate(percentage = round(100 * doc_count / total_docs, 2),
         doc_ratio  = doc_count / total_docs) %>%
  arrange(year, topic)

write_csv(topic_doc_analysis, "output/patent_doc_analysis_over_time.csv")


# ==============================================================
# 14. Representative Documents per Topic
# ==============================================================

get_top_docs <- function(stm_model, meta_data, patent_data,
                         topic_labels, n_docs = 5) {
  theta <- stm_model$theta
  top_docs_list <- list()
  
  for (topic in 1:ncol(theta)) {
    top_indices <- order(theta[, topic], decreasing = TRUE)[1:n_docs]
    topic_docs <- data.frame(
      Topic             = topic,
      Topic_Label       = topic_labels[topic],
      Doc_Index         = top_indices,
      Topic_Probability = round(theta[top_indices, topic], 4),
      Country           = meta_data$country[top_indices],
      Publication_Date  = patent_data$`Publication Date`[top_indices],
      Title             = patent_data$Title[top_indices],
      Abstract_Preview  = patent_data$Preprocessed_Abstract[top_indices],
      stringsAsFactors  = FALSE
    )
    top_docs_list[[topic]] <- topic_docs
  }
  
  do.call(rbind, top_docs_list)
}

representative_docs <- get_top_docs(
  stm_model    = stm_model,
  meta_data    = out$meta,
  patent_data  = patent,
  topic_labels = topic_titles_en,
  n_docs       = 5
)

topic_summary <- representative_docs %>%
  group_by(Topic, Topic_Label) %>%
  summarise(
    Avg_Probability     = round(mean(Topic_Probability), 4),
    Most_Common_Country = names(sort(table(Country), decreasing = TRUE))[1],
    Date_Range          = paste(min(Publication_Date, na.rm = TRUE), "~",
                                max(Publication_Date, na.rm = TRUE)),
    .groups = "drop"
  )

write_xlsx(list(
  "Representative_Docs" = representative_docs,
  "Topic_Summary"       = topic_summary
), "output/patent_stm_topic_analysis_results.xlsx")
