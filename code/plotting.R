#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidytext)
  library(lubridate)
})

calc_facet_dims <- function(ngroups) {
  n_safe <- max(1L, as.integer(ngroups))
  ncol <- ceiling(sqrt(n_safe))
  nrow <- ceiling(n_safe / ncol)
  list(
    ncol = ncol,
    nrow = nrow,
    width = max(8, ncol * 3.5),
    height = max(6, nrow * 2.8)
  )
}

# Function to plot the frequency distribution of terms
# plot_term_frequency <- function(docs_words, group_var = "document", title="Term Frequency Distribution", xlab="Terms Frequency", ylab="Count") {
#   ngroups <- dplyr::n_distinct(docs_words[[group_var]])

#     ncol <- ceiling(sqrt(ngroups))
#     nrow <- ceiling(ngroups / ncol)

#     width  <- max(8,  ncol * 3.5)
#     height <- max(6,  nrow * 2.8)

#   # ggplot(data = docs_words, aes(n/total, fill = document)) +
#   ggplot(data = docs_words, aes(n/total, fill = .data[[group_var]])) +
#     geom_histogram(show.legend = FALSE, bins = 30) +
#     # facet_wrap(~document, ncol = 3, scales = "free_y") +
#     facet_wrap(vars(.data[[group_var]]), ncol = ncol, scales = "free_y") +
#     ggtitle(title) +
#     xlab(xlab) +
#     ylab(ylab) +
#     theme_minimal()+
#     theme(legend.position = "none")
# }

plot_term_frequency <- function(docs_words, group_var = "document", title = "Term Frequency Distribution", xlab = "Term frequency (n / total)", ylab = "Count") {
  ngroups <- dplyr::n_distinct(docs_words[[group_var]])
  dims <- calc_facet_dims(ngroups)

  p <- ggplot(docs_words, aes(x = n / total, fill = .data[[group_var]])) +
    geom_histogram(show.legend = FALSE, bins = 30) +
    facet_wrap(vars(.data[[group_var]]), ncol = dims$ncol, scales = "free_y") +
    ggtitle(title) +
    xlab(xlab) +
    ylab(ylab) +
    theme_minimal() +
    theme(legend.position = "none")

  attr(p, "width") <- dims$width
  attr(p, "height") <- dims$height
  return(p)
}

# Function to apply Zipf's Law and graph
# plot_zipfs_law <- function(docs_words, group_var = "document", title="Zipf's Law", xlab="Range", ylab="Term Frequency") {
#   freq_by_rank <- docs_words %>% 
#   # group_by(document) %>% 
#   group_by(.data[[group_var]]) %>% 
#   mutate(rank = row_number(), frecuencia_de_termino = n/total) %>% 
#   ungroup()
  
#   # ngroups <- dplyr::n_distinct(docs_words[[group_var]])

#   # ncol <- ceiling(sqrt(ngroups))
#   # nrow <- ceiling(ngroups / ncol)

#   # width  <- max(8,  ncol * 3.5)
#   # height <- max(6,  nrow * 2.8)

#   # ggplot(freq_by_rank, aes(rank, frecuencia_de_termino, color = document)) + 
#   ggplot(freq_by_rank, aes(rank, frecuencia_de_termino, color = .data[[group_var]])) + 
#     # geom_line(size = 1, alpha = 0.8, show.legend = FALSE) + 
#     geom_line(linewidth = 1, alpha = 0.8, show.legend = FALSE) +
#     scale_x_log10() +
#     scale_y_log10() +
#     ggtitle(title) +
#     xlab(xlab) +
#     ylab(ylab) +
#     theme_minimal()
# }

plot_zipfs_law <- function(docs_words, group_var = "document", title = "Zipf's Law", xlab = "Rank", ylab = "Term frequency (n / total)") {
  freq_by_rank <- docs_words %>%
    group_by(.data[[group_var]]) %>%
    mutate(rank = row_number(), term_freq = n / total) %>%
    ungroup()

  p <- ggplot(freq_by_rank, aes(x = rank, y = term_freq, color = .data[[group_var]])) +
    geom_line(linewidth = 1, alpha = 0.8, show.legend = FALSE) +
    scale_x_log10() +
    scale_y_log10() +
    ggtitle(title) +
    xlab(xlab) +
    ylab(ylab) +
    theme_minimal()

  return(p)
}

# Function to graph TF-IDF
# plot_tf_idf <- function(docs_words, group_var = "document", title="Top 10 Words by TF-IDF", xlab=NULL, ylab="tf-idf") {
#   ngroups <- dplyr::n_distinct(docs_words[[group_var]])

#   ncol <- ceiling(sqrt(ngroups))
#   nrow <- ceiling(ngroups / ncol)

#   width  <- max(8,  ncol * 3.5)
#   height <- max(6,  nrow * 2.8)
  
#   docs_words %>%
#     select(-total) %>%
#     # arrange(desc(tf_idf)) %>%
#     # mutate(word = factor(word, levels = rev(unique(word)))) %>% 
#     # group_by(document) %>% 
#     # top_n(10) %>% 
#     # group_by(document) %>%
#     group_by(.data[[group_var]]) %>%
#     slice_max(order_by = tf_idf, n = 10, with_ties = FALSE) %>%
#     ungroup() %>%
#     # mutate(word = reorder_within(word, tf_idf, document)) %>%
#     # ggplot(aes(word, tf_idf, fill = document)) +
#     mutate(word = reorder_within(word, tf_idf, .data[[group_var]])) %>%
#     ggplot(aes(word, tf_idf, fill = .data[[group_var]])) +
#     geom_col(show.legend = FALSE) +
#     labs(x = xlab, y = ylab) +
#     scale_x_reordered() +
#     # facet_wrap(~document, ncol = 3, scales = "free") +
#     facet_wrap(vars(.data[[group_var]]), ncol = ncol, scales = "free") +
#     coord_flip()
#     # facet_wrap(~document, ncol = 3, scales = "free") +
#     # coord_flip() +
#     # ggtitle(title) +
#     # theme_minimal()
# }

plot_tf_idf <- function(docs_words, group_var = "document", title = "Top 10 Words by TF-IDF", xlab = NULL, ylab = "TF-IDF", top_n = 10L) {
  ngroups <- dplyr::n_distinct(docs_words[[group_var]])
  dims <- calc_facet_dims(ngroups)

  p <- docs_words %>%
    select(-dplyr::any_of("total")) %>%
    group_by(.data[[group_var]]) %>%
    slice_max(order_by = tf_idf, n = top_n, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(word = tidytext::reorder_within(word, tf_idf, .data[[group_var]])) %>%
    ggplot(aes(x = word, y = tf_idf, fill = .data[[group_var]])) +
    geom_col(show.legend = FALSE) +
    tidytext::scale_x_reordered() +
    facet_wrap(vars(.data[[group_var]]), ncol = dims$ncol, scales = "free") +
    coord_flip() +
    ggtitle(title) +
    labs(x = xlab, y = ylab) +
    theme_minimal()

  attr(p, "width") <- dims$width
  attr(p, "height") <- dims$height
  return(p)
}

# Plot top N most frequent words per group
# plot_top_10 <- function(docs_words, group_var = "document", title="Top 10 Most Frequent Words per Document", xlab=NULL, ylab="Number of words") {
#   ngroups <- dplyr::n_distinct(docs_words[[group_var]])

#   ncol <- ceiling(sqrt(ngroups))
#   nrow <- ceiling(ngroups / ncol)

#   width  <- max(8,  ncol * 3.5)
#   height <- max(6,  nrow * 2.8)
  
#   # ggplot(docs_words, aes(x = reorder_within(word, n, document), y = n, fill = document)) +
#   ggplot(docs_words, aes(x = reorder_within(word, n, .data[[group_var]]), y = n, fill = .data[[group_var]])) +
#     geom_bar(stat = "identity") +
#     scale_x_reordered() +
#     # facet_wrap(~document, ncol = 3, scales = "free") +
#     facet_wrap(vars(.data[[group_var]]), ncol = ncol, scales = "free") +
#     theme_minimal() +
#     theme(legend.position = "none") +
#     ggtitle(title) +
#     labs(x = xlab, y = ylab) +
#     coord_flip()
# }

plot_top_10 <- function(docs_words, group_var = "document", title = "Top 10 Most Frequent Words", xlab = NULL, ylab = "Frequency", top_n = 10L) {
  ngroups <- dplyr::n_distinct(docs_words[[group_var]])
  dims <- calc_facet_dims(ngroups)

  p <- docs_words %>%
    group_by(.data[[group_var]]) %>%
    slice_max(order_by = n, n = top_n, with_ties = FALSE) %>%
    ungroup() %>%
    ggplot(aes(x = tidytext::reorder_within(word, n, .data[[group_var]]), y = n, fill = .data[[group_var]])) +
    geom_col(show.legend = FALSE) +
    tidytext::scale_x_reordered() +
    facet_wrap(vars(.data[[group_var]]), ncol = dims$ncol, scales = "free") +
    coord_flip() +
    ggtitle(title) +
    labs(x = xlab, y = ylab) +
    theme_minimal()

  attr(p, "width") <- dims$width
  attr(p, "height") <- dims$height
  return(p)
}

# Plot top words globally across the whole corpus
# plot_top_global <- function(docs_words, title="Top 10 Most Frequent Words (All Documents)", xlab=NULL, ylab="Number of words") {
#   global_top <- docs_words %>%
#     group_by(word) %>%
#     summarise(total_n = sum(n), .groups = 'drop') %>%
#     # arrange(desc(total_n)) %>%
#     # top_n(30, total_n)
#     slice_max(order_by = total_n, n = 30, with_ties = FALSE)
  
#   ggplot(global_top, aes(x = reorder(word, total_n), y = total_n)) +
#     geom_col(fill = "#0072B2") +
#     coord_flip() +
#     theme_minimal() +
#     ggtitle(title) +
#     labs(x = xlab, y = ylab)
# }

plot_top_global <- function(docs_words, title = "Top 30 Most Frequent Words (All Documents)", xlab = NULL, ylab = "Number of words", top_n = 30L) {
  global_top <- docs_words %>%
    group_by(word) %>%
    summarise(total_n = sum(n), .groups = "drop") %>%
    slice_max(order_by = total_n, n = top_n, with_ties = FALSE)

  ggplot(global_top, aes(x = reorder(word, total_n), y = total_n)) +
    geom_col(fill = "#0072B2") +
    coord_flip() +
    ggtitle(title) +
    labs(x = xlab, y = ylab) +
    theme_minimal()
}

# # Funtion to extract year from date column
# extract_year <- function(df) {
#   df %>%
#     mutate(year = year(dmy(date)))
# }

# Plot total words per year
# plot_words_per_year <- function(df, title="Frequency Distribution of Terms by Year", xlab="Year", ylab="Total Words") {
#   words_per_year <- df %>%
#     # extract_year() %>%
#     group_by(year) %>%
#     # summarise(total_words = n())
#     summarise(total_words = n(), .groups = "drop")
  
#   ggplot(words_per_year, aes(year, total_words)) +
#     geom_bar(stat = "identity", fill = "#FF5A5F") +
#     ggtitle(title) +
#     xlab(xlab) +
#     ylab(ylab) +
#     theme_minimal()
# }

plot_words_per_year <- function(df, title = "Frequency Distribution of Terms by Year", xlab = "Year", ylab = "Total Words") {
  words_per_year <- df %>%
    group_by(year) %>%
    summarise(total_words = n(), .groups = "drop")

  ggplot(words_per_year, aes(x = year, y = total_words)) +
    geom_col(fill = "#FF5A5F") +
    ggtitle(title) +
    xlab(xlab) +
    ylab(ylab) +
    theme_minimal()
}

# Plot total words per year and document
# plot_words_per_year_and_doc <- function(df, title="Term Frequency Distribution by Year and by Document", xlab="Year", ylab="Total Words per documents") {
#   ngroups <- dplyr::n_distinct(docs_words[[group_var]])

#   ncol <- ceiling(sqrt(ngroups))
#   nrow <- ceiling(ngroups / ncol)

#   width  <- max(8,  ncol * 3.5)
#   height <- max(6,  nrow * 2.8)
  
#   words_per_year_and_doc <- df %>%
#     # extract_year() %>%
#     group_by(document, year) %>%
#     summarise(total_words = n(), .groups = 'drop')
  
#   ggplot(words_per_year_and_doc, aes(x = factor(year), y = total_words, fill = document)) +
#     geom_bar(stat = "identity") +
#     facet_wrap(~ document, ncol = ncol, scales = "free") +
#     ggtitle(title) +
#     xlab(xlab) +
#     ylab(ylab) +
#     theme_minimal() +
#     theme(axis.text.x = element_text(angle = 45, hjust = 1))
# }

plot_words_per_year_and_doc <- function(df, title = "Term Frequency Distribution by Year and by Document", xlab = "Year", ylab = "Total Words per document") {
  ngroups <- dplyr::n_distinct(df$document)
  dims <- calc_facet_dims(ngroups)

  words_per_year_and_doc <- df %>%
    group_by(document, year) %>%
    summarise(total_words = n(), .groups = "drop")

  p <- ggplot(words_per_year_and_doc, aes(x = factor(year), y = total_words, fill = document)) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~ document, ncol = dims$ncol, scales = "free") +
    ggtitle(title) +
    xlab(xlab) +
    ylab(ylab) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  attr(p, "width") <- dims$width
  attr(p, "height") <- dims$height
  return(p)
}

# Save ggplot object to PDF using explicit dimensions, plot attributes, or fallback defaults
# save_plot_to_pdf <- function(plot, filename, width = 8, height = 6) {
#     if (is.null(width))
#         width <- attr(plot, "width")

#     if (is.null(width))
#         width <- 8

#     if (is.null(height))
#         height <- attr(plot, "height")

#     if (is.null(height))
#         height <- 6

#   dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)

#   ggsave(filename, plot = plot, width = width, height = height, limitsize = FALSE)
# }

save_plot_to_pdf <- function(plot, filename, width = NULL, height = NULL) {
  if (is.null(width)) {
    width <- attr(plot, "width")
  }
  if (is.null(width) || length(width) == 0L || is.na(width)) {
    width <- 8
  }

  if (is.null(height)) {
    height <- attr(plot, "height")
  }
  if (is.null(height) || length(height) == 0L || is.na(height)) {
    height <- 6
  }

  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(filename, plot = plot, width = width, height = height, limitsize = FALSE)
}

