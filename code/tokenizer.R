# module tokenizer text

suppressPackageStartupMessages({
    library(tidyverse)
    library(tidytext)
    library(stopwords)
})
# call the clean text module to use the custom stopwords path
source("code/clean_text.R")

load_stopwords <- function(language, custom_stopwords_path = NULL) {
    lang_clean <- tolower(trimws(as.character(language)))

    if (lang_clean %in% c("es", "sp")) {
        stopwords_vec <- stopwords::stopwords(language = "es", source = "stopwords-iso")
    } else if (lang_clean %in% c("en")) {
        stopwords_vec <- stopwords::stopwords(language = "en", source = "stopwords-iso")
    } else {
        stop("ERROR [Tokenizer]: Invalid language. Use 'es'/'sp' or 'en'.")
    }

    # Integrate personalized stopwords
    # if (!is.null(custom_stopwords_path) && nzchar(trimws(custom_stopwords_path)) && custom_stopwords_path != "null") {
    #     if (file.exists(custom_stopwords_path)) {
    #         cat("[Tokenizer] Charge personalized stopword:", custom_stopwords_path, "\n")

    #         # Read file and process custom stopwords
    #         custom_words <- readLines(custom_stopwords_path, warn = FALSE) %>%
    #             vapply(clean_general_text, FUN.VALUE = character(1)) %>%
    #             # sapply(clean_general_text) %>%
    #             # tolower() %>%
    #             trimws()

    #         custom_words <- custom_words[custom_words != ""]

    #         # Merge with default stopwords and ensure uniqueness
    #         stopwords_list <- unique(c(stopwords_list, custom_words))
    #     } else {
    #         warning(paste("Don't find personalized stopword file:", custom_stopwords_path, ". We use stopword default."))
    #     }
    # }
    # return(stopwords_list)

    if (!is.null(custom_stopwords_path) && length(custom_stopwords_path) == 1L && !is.na(custom_stopwords_path) && nzchar(trimws(custom_stopwords_path)) && tolower(trimws(custom_stopwords_path)) != "null") {

    if (file.exists(custom_stopwords_path)) {
      message("[Tokenizer] Loading custom stopwords from: ", custom_stopwords_path)

      raw_custom <- readLines(custom_stopwords_path, warn = FALSE)
      clean_custom <- vapply(
        raw_custom,
        function(line) clean_general_text(line, strip_accents = TRUE),
        FUN.VALUE = character(1),
        USE.NAMES = FALSE
      )
      clean_custom <- trimws(clean_custom)
      clean_custom <- clean_custom[nzchar(clean_custom)]

      stopwords_vec <- unique(c(stopwords_vec, clean_custom))
    } else {
      warning(paste("Custom stopwords file not found:", custom_stopwords_path, "- using default stopwords."))
    }
  }

  return(stopwords_vec)
}

# # Internal function to proccess complex n-grams
# generate_ngrams <- function(df, n) {
#     df %>%
#         unnest_tokens(word, text, token = "ngrams", n = n) %>%
#         separate(word, into = paste0("word", 1:n), sep = " ", fill = "right") %>%
#         filter(across(starts_with("word"), ~ !is.na(.) & !grepl("\\d+", .) & !(tolower(.) %in% stopwords_list))) %>%
#         unite(word, starts_with("word"), sep = " ")
# }

tokenize_corpus <- function(paragraphs_df, language, ngram_number, custom_stopwords_path = NULL, min_word_length = 2L, remove_numbers = TRUE, drop_any_stopword = TRUE) {
  min_len <- as.integer(min_word_length)
  if (is.na(min_len) || min_len < 1L) {
    stop("ERROR [Tokenizer]: 'min_word_length' must be an integer >= 1.")
  }

  stopwords_vec <- load_stopwords(language, custom_stopwords_path)

  is_valid_token <- function(x) {
    if (is.na(x) || !nzchar(x)) {
      return(FALSE)
    }
    token_lc <- tolower(x)
    if (nchar(token_lc) < min_len) {
      return(FALSE)
    }
    if (isTRUE(remove_numbers) && grepl("\\d+", token_lc, perl = TRUE)) {
      return(FALSE)
    }
    if (isTRUE(drop_any_stopword) && (token_lc %in% stopwords_vec)) {
      return(FALSE)
    }
    return(TRUE)
  }

  generate_ngrams <- function(df, n_val) {
    word_cols <- paste0("word", seq_len(n_val))

    df %>%
      tidytext::unnest_tokens(word, text, token = "ngrams", n = n_val) %>%
      tidyr::separate(word, into = word_cols, sep = " ", fill = "right") %>%
      dplyr::filter(dplyr::if_all(dplyr::all_of(word_cols), ~ vapply(.x, is_valid_token, logical(1)))) %>%
      tidyr::unite(word, dplyr::all_of(word_cols), sep = " ")
  }

  ngram_str <- as.character(ngram_number)

  if (ngram_str %in% c("1", "")) {
    tokens_df <- paragraphs_df %>%
      tidytext::unnest_tokens(word, text) %>%
      dplyr::filter(vapply(word, is_valid_token, logical(1)))
  } else if (ngram_str %in% c("2", "3", "4")) {
    tokens_df <- generate_ngrams(paragraphs_df, as.integer(ngram_str))
  } else {
    stop("ERROR [Tokenizer]: Invalid ngram value. Use 1, 2, 3 or 4.")
  }

  tokens_df <- tokens_df %>%
    dplyr::filter(!is.na(word) & nzchar(trimws(word)))

  return(tokens_df)
}

# # Orchestrate the tokenization process
# tokenize_corpus <- function(paragraphs_df, language, ngram_number, custom_stopwords_path = NULL) {
#     stopwords_list <- load_stopwords(language, custom_stopwords_path)

#     # Internal function to proccess complex n-grams
#     generate_ngrams <- function(df, n) {
#         df %>%
#             unnest_tokens(word, text, token = "ngrams", n = n) %>%
#             separate(word, into = paste0("word", 1:n), sep = " ", fill = "right") %>%
#             filter(across(starts_with("word"), ~ !is.na(.) & !grepl("\\d+", .) & !(tolower(.) %in% stopwords_list))) %>%
#             unite(word, starts_with("word"), sep = " ")
#     }

#     ngram_str <- as.character(ngram_number)

#     if (ngram_str == "1" || ngram_str == "") {
#         tokens_df <- paragraphs_df %>%
#             unnest_tokens(word, text) %>%
#             filter(!grepl("\\d+", word) & !(tolower(word) %in% stopwords_list))
#     } else if (ngram_str %in% c("2", "3", "4")) {
#         tokens_df <- generate_ngrams(paragraphs_df, as.numeric(ngram_str))
#     } else {
#         stop("ERROR [Tokenizer]: Invalid ngram value. Use 1, 2, 3 or 4.")
#     }

#     tokens_df <- tokens_df %>% filter(!is.na(word) & word != "")

#     return(tokens_df)
# }