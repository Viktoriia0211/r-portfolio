install.packages(c("tidyverse", "tidytext", "quanteda", "quanteda.textstats",
                    "stm", "pdftools", "tesseract"))
tesseract::tesseract_download("eng")

library(tidyverse)           
library(tidytext)            
library(quanteda)           
library(quanteda.textstats) 

# ---- Folders ----
pdf_dir <- "pdf"       # original reports (not uploaded to GitHub)
txt_dir <- "texts"     
fig_dir <- "figures"
dir.create(fig_dir, showWarnings = FALSE)

# ---- Companies ----
region_levels   <- c("EU", "USA", "China")
industry_levels <- c("Auto", "Cosmetics")

page_ranges <- read_csv("data/page_ranges.csv", show_col_types = FALSE)

meta <- page_ranges %>%
  transmute(doc,
            region   = factor(region,   levels = region_levels),
            industry = factor(industry, levels = industry_levels))
stopifnot(!anyNA(meta$region), !anyNA(meta$industry))   

doc_order <- meta %>% arrange(industry, region, doc) %>% pull(doc)

region_colors <- c(EU = "#3A5FCD", USA = "#458B00", China = "#EE9A00")

# ---- Words we remove ----
company_words <- c("tesla", "rivian", "geely", "nio", "saic", "renault", "stellantis",
                   "mercedes", "benz", "beiersdorf", "nivea", "coty", "henkel",
                   "kenvue", "colgate", "palmolive", "puig", "yatsen", "jahwa",
                   "chicmax", "shanghai", "general", "motors", "motor", "gm")

report_words <- c("group", "report", "reports", "annual", "page", "pages", "figure",
                  "table", "appendix", "esg", "highlights")

standard_words <- c("esrs", "csrd", "sfdr", "tcfd", "sasb", "gri", "sdg",
                    "llc", "reserved")

# ---- Reading ----

# Read all .txt files and attach the metadata
load_docs <- function() {
  files   <- file.path(txt_dir, paste0(meta$doc, ".txt"))
  missing <- files[!file.exists(files)]
  if (length(missing) > 0) {
    stop("Missing text files (run script 01 first):\n",
         paste(missing, collapse = "\n"), call. = FALSE)
  }
  meta %>%
    mutate(text  = map_chr(files, read_file),
           group = paste(industry, region, sep = " - ")) %>%
    arrange(doc)
}

# Cleaning 1
tokenize_basic <- function(docs) {
  corpus(docs, docid_field = "doc", text_field = "text") %>%
    tokens(remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE) %>%
    tokens_tolower() %>%
    tokens_remove(stopwords("english"))
}

# Cleaning 2
tokenize_words <- function(docs) {
  tokenize_basic(docs) %>%
    tokens_remove(c(company_words, report_words)) %>%
    tokens_select("^[a-z]+$", valuetype = "regex") %>%
    tokens_select(min_nchar = 3)
}




# ---- Pdf to text ----

library(pdftools)    
library(tesseract)  

eng <- tesseract("eng")

# ---- OCR ----

ocr_page <- function(pdf_path, page, dpi = 300) {
  img <- suppressWarnings(      # pdftools prints a harmless sprintf warning here
    pdf_convert(pdf_path, pages = page, dpi = dpi, format = "png",
                filenames = tempfile(fileext = ".png"), verbose = FALSE)
  )
  on.exit(unlink(img))
  ocr(img, engine = eng)
}


looks_like_text <- function(txt, min_avg_len = 3.3) {
  words <- str_extract_all(str_to_lower(txt), "[a-z]+")[[1]]
  length(words) > 0 && mean(nchar(words)) >= min_avg_len
}

clean_text <- function(x) {
  x %>%
    str_replace_all("[\\p{Han}\\p{Hiragana}\\p{Katakana}\\p{Hangul}]", " ") %>% 
    str_replace_all("[\\x{3000}-\\x{303F}\\x{FF00}-\\x{FFEF}]", " ") %>%       
    str_replace_all("([a-z])-\\s*\\n\\s*([a-z])", "\\1\\2") %>%                
    str_replace_all("(?m)^\\s*\\d+\\s*$", "") %>%                              
    str_replace_all("[ \\t]+", " ") %>%
    str_replace_all("\\n{3,}", "\n\n")
}


pdf_to_text <- function(pdf_path, from, to, out_file, ocr_mode = "auto", min_chars = 200) {
  pages     <- from:to
  page_text <- pdf_text(pdf_path)[pages]      
  n_ocr     <- 0
  n_dropped <- 0
  
  for (i in seq_along(pages)) {
    page_is_empty <- nchar(str_squish(page_text[i])) < min_chars
    if (ocr_mode == "auto" && page_is_empty) {
      n_ocr    <- n_ocr + 1
      ocr_text <- ocr_page(pdf_path, pages[i])
      if (looks_like_text(ocr_text)) page_text[i] <- ocr_text else n_dropped <- n_dropped + 1
    }
  }
  
  txt <- clean_text(paste(page_text, collapse = "\n\n"))
  writeLines(txt, out_file, useBytes = TRUE)   # saved as UTF-8
  tibble(pages = length(pages), chars = nchar(txt),
         ocr_pages = n_ocr, ocr_dropped = n_dropped)
}


dir.create(txt_dir, showWarnings = FALSE)
results <- list()

for (i in seq_len(nrow(page_ranges))) {
  r        <- page_ranges[i, ]
  pdf_path <- file.path(pdf_dir, r$file)
  out_file <- file.path(txt_dir, paste0(r$doc, ".txt"))
  
  if (file.exists(out_file)) { message("skip (already exists): ", r$doc); next }
  if (!file.exists(pdf_path)) { message("PDF NOT FOUND: ", pdf_path); next }
  
  n_total <- pdf_length(pdf_path)
  from    <- if (is.na(r$from)) 1 else r$from
  to      <- if (is.na(r$to)) n_total else r$to
  stopifnot(from >= 1, from <= to, to <= n_total)   # page range must fit in the file
  
  message("[", i, "/", nrow(page_ranges), "] ", r$doc, ": pages ", from, "-", to)
  results[[r$doc]] <- pdf_to_text(pdf_path, from, to, out_file, ocr_mode = r$ocr)
}

if (length(results) > 0) {
  bind_rows(results, .id = "doc") %>%
    mutate(chars_per_page = round(chars / pages)) %>%
    print(n = Inf)
}



# Esg dictionary

docs <- load_docs()

esg_dict_full <- dictionary(list(
  Environmental = c("climate", "emission*", "carbon", "co2", "greenhouse", "warming",
                    "biodiversity", "water", "waste", "pollution", "renewable",
                    "decarboni*", "sustainabi*", "circular", "recycl*", "netzero",
                    "scope1", "scope2", "scope3"),
  Social = c("human rights", "labor", "employee*", "workforce", "community",
             "diversity", "inclusion", "equality", "gender", "safety", "health",
             "training", "education", "stakeholder*", "social", "team",
             "investor*", "agencies", "civil", "rights", "partners"),
  Governance = c("governance", "board", "director*", "ethic*", "transparen*",
                 "anti-corruption", "audit", "corporate governance"),
  Innovation = c("innovation", "innovative", "technology", "digital", "research",
                 "development", "solution*", "future", "advanced", "smart", "ai",
                 "autonomous", "electric", "battery", "performance", "vision",
                 "mission", "transformation", "action"),
  Risk = c("risk", "regulation*", "regulatory", "compliance", "legal", "penalty",
           "violation", "due diligence", "csrd", "sfdr", "esrs", "uncertainty",
           "incident", "litigation", "liability", "control", "oversight",
           "safeguard", "reputation"),
  Supply_Chain = c("supply chain", "supplier*", "sourcing", "procurement",
                   "traceability", "vendor*", "upstream", "downstream",
                   "component", "distribution", "freight", "shipment",
                   "transport", "monitor", "inspect*")
))


generic_words <- c("sustainabi*", "development", "performance", "action", "control")
esg_dict <- dictionary(lapply(as.list(esg_dict_full), setdiff, y = generic_words))

category_labels <- c(Environmental = "Environmental", Social = "Social",
                     Governance = "Governance", Innovation = "Innovation",
                     Risk = "Risk", Supply_Chain = "Supply chain")
category_colors <- setNames(
  c("#458B00", "#3A5FCD", "#8B5742", "#EE9A00", "#EE0000", "#6959CD"),
  category_labels
)


toks <- tokenize_basic(docs)

count_categories <- function(dict) {
  toks %>%
    tokens_lookup(dictionary = dict, exclusive = TRUE) %>%   
    dfm(tolower = FALSE) %>%                                 
    convert(to = "data.frame") %>%
    rename(doc = doc_id) %>%
    left_join(meta, by = "doc") %>%
    mutate(words = as.numeric(ntoken(toks)[doc])) %>%        
    pivot_longer(all_of(names(dict)), names_to = "category", values_to = "hits") %>%
    group_by(doc) %>%
    mutate(percent  = hits / sum(hits) * 100,               
           per_1000 = hits / words * 1000) %>%               # intensity: hits per 1000 words
    ungroup() %>%
    mutate(category = factor(category_labels[category], levels = category_labels),
           doc      = factor(doc, levels = doc_order))
}

cat_strict <- count_categories(esg_dict)
cat_strict %>% select(doc, region, industry, category, hits, percent, per_1000) %>% print(n = 20)

## ---- Plot 1: average structure by region ----
region_summary <- cat_strict %>%
  group_by(region, category) %>%
  summarise(avg_percent = mean(percent), .groups = "drop")

p_regions <- ggplot(region_summary, aes(region, avg_percent, fill = category)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = paste0(round(avg_percent, 1), "%")),
            position = position_dodge(width = 0.9), vjust = -0.5, size = 3) +
  scale_fill_manual(values = category_colors) +
  labs(title = "ESG narrative structure by region",
       x = "Region", y = "Average share (%)", fill = "Category") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

p_regions
ggsave(file.path(fig_dir, "categories_by_region.png"), p_regions,
       width = 11, height = 6.5, dpi = 300)

## ---- Plot 2: structure of every report ----
p_companies <- ggplot(cat_strict, aes(doc, percent, fill = category)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = ifelse(percent >= 4, paste0(round(percent), "%"), "")),
            position = position_stack(vjust = 0.5), size = 2.8, color = "white") +
  facet_wrap(~region, scales = "free_x", ncol = 3) +
  scale_fill_manual(values = category_colors) +
  labs(title = "ESG narrative structure by company and region",
       x = NULL, y = "%", fill = "Category") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 15),
        axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
        strip.text = element_text(size = 13, face = "bold"),
        strip.background = element_rect(fill = "grey95", color = NA),
        legend.position = "bottom",
        panel.spacing = unit(1, "cm"))

p_companies
ggsave(file.path(fig_dir, "categories_by_company.png"), p_companies,
       width = 14, height = 7.5, dpi = 300)

## ---- Plot 3: intensity (hits per 1000 words) ----

p_intensity <- ggplot(cat_strict, aes(doc, per_1000, fill = category)) +
  geom_col(width = 0.7) +
  facet_wrap(~region, scales = "free_x", ncol = 3) +
  scale_fill_manual(values = category_colors) +
  labs(title = "ESG dictionary intensity",
       x = NULL, y = "Dictionary hits per 1000 words", fill = "Category") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 15),
        axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
        strip.text = element_text(size = 13, face = "bold"),
        legend.position = "bottom")

p_intensity
ggsave(file.path(fig_dir, "categories_intensity.png"), p_intensity,
       width = 14, height = 7.5, dpi = 300)


cat_full <- count_categories(esg_dict_full)

bind_rows(full = cat_full, strict = cat_strict, .id = "dictionary") %>%
  group_by(dictionary, region, category) %>%
  summarise(avg = round(mean(percent), 1), .groups = "drop") %>%
  pivot_wider(names_from = dictionary, values_from = avg) %>%
  arrange(region, category) %>%
  print(n = Inf)



# ---- Clustering ----

toks    <- tokenize_words(docs)
dfm_all <- dfm(toks) %>%
  dfm_trim(min_docfreq = 3)     # keep words used in at least 3 reports (rarer ones add noise)

dim(dfm_all)                   

# ---- Distance between reports ----
sim <- textstat_simil(dfm_tfidf(dfm_all), method = "cosine", margin = "documents")
hc  <- hclust(as.dist(1 - as.matrix(sim)), method = "ward.D2")

# ---- Dendrogram ----
hc_labeled <- hc
hc_labeled$labels <- paste0(hc$labels,
                            " (", meta$industry[match(hc$labels, meta$doc)],
                            ", ", meta$region[match(hc$labels, meta$doc)], ")")

draw_dendrogram <- function() {
  plot(hc_labeled, hang = -1, cex = 0.9, xlab = "", sub = "",
       main = "Similarity of reports (tf-idf, cosine, Ward)")
}

draw_dendrogram()
png(file.path(fig_dir, "clusters_dendrogram.png"), width = 2400, height = 1400, res = 250)
draw_dendrogram()
dev.off()


cl <- cutree(hc, k = 3)
cluster_table <- tibble(doc = names(cl), cluster = cl) %>% left_join(meta, by = "doc")

cluster_table %>% arrange(cluster, industry, region) %>% print(n = Inf)
table(cluster = cluster_table$cluster, industry = cluster_table$industry)
table(cluster = cluster_table$cluster, region   = cluster_table$region)

# ---- Which words characterise each cluster ----
# chi-square is used as a ranking of words, not as a significance test:
docvars(dfm_all, "cluster") <- cl[docnames(dfm_all)]
dfm_cl <- dfm_group(dfm_all, groups = docvars(dfm_all, "cluster"))

key_words <- lapply(docnames(dfm_cl), function(g) {
  textstat_keyness(dfm_cl, target = g, measure = "chi2") %>%
    head(12) %>%
    mutate(cluster = paste("Cluster", g))
}) %>% bind_rows()

p_keyness <- key_words %>%
  mutate(feature = reorder_within(feature, chi2, cluster)) %>%
  ggplot(aes(chi2, feature, fill = cluster)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~cluster, scales = "free") +
  scale_y_reordered() +
  labs(title = "Words characteristic of each cluster", x = "Keyness (chi-square)", y = NULL) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

p_keyness
ggsave(file.path(fig_dir, "clusters_keyness.png"), p_keyness, width = 11, height = 6, dpi = 300)

cluster_with <- function(drop_words = character(), method = "ward.D2", k = 3) {
  d <- dfm_all %>% dfm_remove(drop_words) %>% dfm_tfidf()
  s <- textstat_simil(d, method = "cosine", margin = "documents")
  cutree(hclust(as.dist(1 - as.matrix(s)), method = method), k = k)
}

format_words <- c("esrs", "statement", "consolidated", "additional", "information")

tibble(doc        = names(cl),
       base       = cl,
       no_format  = cluster_with(format_words)[names(cl)],
       average    = cluster_with(method = "average")[names(cl)],
       four       = cluster_with(k = 4)[names(cl)]) %>%
  arrange(base) %>%
  print(n = Inf)



# ---- Topic model ----

library(stm)

# ---- Cut every report into chunks ----

toks <- tokenize_words(docs)

set.seed(42)                                   
chunks <- tokens_chunk(toks, size = 300)
docvars(chunks, "doc") <- sub("\\.\\d+$", "", docnames(chunks))   

chunks_keep <- tibble(chunk = docnames(chunks), doc = docvars(chunks, "doc")) %>%
  group_by(doc) %>%
  slice_sample(n = 30) %>%                     
  pull(chunk)
chunks <- chunks[docnames(chunks) %in% chunks_keep]

table(docvars(chunks, "doc"))                  # chunks per company

# ---- Word matrix + metadata in the format the stm package needs ----
topic_stop <- c("galaxy", "lynk", "nomi", "ncap", "tfs", "tesa", "ses")  

dfm_chunks <- dfm(chunks) %>%
  dfm_trim(min_docfreq = 5) %>%                
  dfm_remove(topic_stop)
dfm_chunks <- dfm_chunks[ntoken(dfm_chunks) > 0, ]

chunk_meta <- tibble(doc = docvars(dfm_chunks, "doc")) %>%
  left_join(meta, by = "doc") %>%
  mutate(across(c(region, industry), as.character)) %>%
  as.data.frame()

stm_in <- convert(dfm_chunks, to = "stm", docvars = chunk_meta)

# ---- Fit the model (8 topics) ----
K <- 8
fit <- stm(stm_in$documents, stm_in$vocab, K = K,
           prevalence = ~ region + industry, data = stm_in$meta,
           init.type = "Spectral", max.em.its = 75, verbose = FALSE)

frex <- labelTopics(fit, n = 8)$frex
for (k in seq_len(K)) cat("Topic", k, ":", paste(frex[k, ], collapse = ", "), "\n")

# ---- Topics ----
# CHECK the FREX words printed above first: topic numbers can change between runs.
# If the order differs, rename the topics here before making the heatmap.
topic_names <- c("Security, privacy & ethics", "ESRS: biodiversity & taxonomy",
                 "Product quality & users", "Employees & safety",
                 "Governance & suppliers", "Packaging, waste & water",
                 "Brand narrative", "EVs, batteries & charging")
stopifnot(length(topic_names) == K)

# ---- Heatmap: average share of each topic in each company ----
theta <- as.data.frame(fit$theta)              
colnames(theta) <- topic_names
theta$doc <- stm_in$meta$doc

topic_shares <- theta %>%
  group_by(doc) %>%
  summarise(across(everything(), mean), .groups = "drop") %>%
  pivot_longer(-doc, names_to = "topic", values_to = "share") %>%
  mutate(doc   = factor(doc, levels = rev(doc_order)),
         topic = factor(topic, levels = topic_names))

p_topics <- ggplot(topic_shares, aes(topic, doc, fill = share)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(share * 100)), size = 3) +
  scale_fill_gradient(low = "white", high = "#2C5F8A", name = "Share") +
  labs(title = "Share of topics in reports (STM, K = 8)", x = NULL, y = NULL) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 35, hjust = 1))

p_topics
ggsave(file.path(fig_dir, "topics_heatmap.png"), p_topics, width = 11, height = 7, dpi = 300)



# ---- Ngrams ---- 

stop_ngrams <- c(stop_words$word, company_words, report_words, standard_words)
n_docs      <- docs %>% count(group, name = "n_docs")     # reports per group

top_ngrams <- function(n, top_n = 10, min_docs = 1, exclude = character()) {
  word_cols <- paste0("w", seq_len(n))
  
  docs %>%
    unnest_tokens(ngram, text, token = "ngrams", n = n) %>%
    filter(!is.na(ngram)) %>%
    separate(ngram, word_cols, sep = " ", remove = FALSE) %>%
    filter(if_all(all_of(word_cols),
                  ~ !.x %in% stop_ngrams & str_detect(.x, "^[a-z]+$") & nchar(.x) > 2)) %>%
    count(doc, group, region, ngram) %>%
    group_by(doc) %>%
    mutate(share = n / sum(n) * 100) %>%                   # share within one report
    group_by(group, region, ngram) %>%
    summarise(share = sum(share), in_docs = n(), .groups = "drop") %>%
    filter(in_docs >= min_docs, !ngram %in% exclude) %>%   # phrase must occur in enough reports
    left_join(n_docs, by = "group") %>%
    mutate(avg_share = share / n_docs) %>%                 # average over the reports of the group
    group_by(group) %>%
    slice_max(avg_share, n = top_n, with_ties = FALSE) %>%
    ungroup()
}

plot_ngrams <- function(df, title) {
  df %>%
    mutate(label = reorder_within(paste0(ngram, " [", in_docs, "/", n_docs, "]"),
                                  avg_share, group)) %>%
    ggplot(aes(avg_share, label, fill = region)) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~group, scales = "free") +
    scale_y_reordered() +
    scale_x_continuous(n.breaks = 3) +
    scale_fill_manual(values = region_colors) +
    labs(title = title,
         subtitle = "[a/b] = phrase appears in a of b reports of the group. Each panel has its own scale.",
         x = "Average share within a report (%)", y = NULL) +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5, size = 9, color = "grey40"),
          axis.text.y = element_text(size = 8),
          strip.text = element_text(size = 10, face = "bold"),
          panel.spacing = unit(1.2, "cm"))
}

# ---- Bigrams ----
p_bigrams <- plot_ngrams(top_ngrams(n = 2, top_n = 12), "Most common bigrams by industry and region")
p_bigrams
ggsave(file.path(fig_dir, "bigrams.png"), p_bigrams, width = 14, height = 9, dpi = 300)

# ---- Trigrams ----

format_phrases <- c("consolidated financial statements", "information sustainability statement")

p_trigrams <- plot_ngrams(top_ngrams(n = 3, top_n = 10, min_docs = 2, exclude = format_phrases),
                          "Most common trigrams by industry and region")
p_trigrams
ggsave(file.path(fig_dir, "trigrams.png"), p_trigrams, width = 14, height = 9, dpi = 300)


