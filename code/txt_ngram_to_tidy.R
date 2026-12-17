#!/usr/bin/env Rscript

# Load specialized modules
# source("code/clean_text.R")
# source("code/document_parser.R")
# source("code/tokenizer.R")

# main_process_texts <- function(directory, language, ngram_number, date_hour, metadata_dir, output_dir, custom_stopwords = NULL) {
main_process_texts <- function(directory, language, ngram_number, date_hour, metadata_dir, output_dir, custom_stopwords = NULL, min_word_length = 2L, remove_numbers = TRUE, drop_any_stopword = TRUE) {

  cat("[1/3] Parsing documents into structured tables...\n")

  # metadata_file <- file.path(output_dir, paste0("data_table_", date_hour, ".txt"))
  metadata_file <- file.path(metadata_dir, paste0("data_table_", date_hour, ".txt"))

  # Step A: Generate structured paragraph dataframe
  paragraphs_df <- parse_documents_to_paragraphs(directory, metadata_file)

  # Save intermediate paragraph structure
  # paragraphs_output <- file.path(output_dir, "paragraphs.tsv")

  # write.table(paragraphs_df, file = paragraphs_output, row.names = FALSE, sep = "\t", quote = FALSE)
  if (nrow(paragraphs_df) > 0L && "text" %in% colnames(paragraphs_df)) {
    paragraphs_df$text <- gsub("[\t\r\n]+", " ", as.character(paragraphs_df$text), perl = TRUE)
  }

  paragraphs_output <- file.path(output_dir, "paragraphs.tsv")
  utils::write.table(paragraphs_df, file = paragraphs_output, row.names = FALSE, sep = "\t", quote = FALSE)

  cat("[2/3] Tokenizing and removing stopwords (N-grams:", ngram_number,")...\n")

  # Step B: Generate tokens
  # tokens_df <- tokenize_corpus(paragraphs_df, language, ngram_number, custom_stopwords_path = custom_stopwords)
  tokens_df <- tokenize_corpus(paragraphs_df, language, ngram_number, custom_stopwords_path = custom_stopwords, min_word_length = min_word_length, remove_numbers = remove_numbers, drop_any_stopword = drop_any_stopword)
  
  if (nrow(tokens_df) > 0L && "word" %in% colnames(tokens_df)) {
    tokens_df$word <- gsub("[\t\r\n]+", " ", as.character(tokens_df$word), perl = TRUE)
  }

  cat("[3/3] Exporting final outputs...\n")
  # Main token output
  # words_output <- file.path(output_dir, paste0("words_", date_hour, ".txt")) # same that paragraphs output

  # write.table(tokens_df, file = words_output, row.names = FALSE, col.names = TRUE, sep = "\t", quote = FALSE)

  # # Generic reusable token table
  # write.table(tokens_df, file = file.path(output_dir, "tokens.tsv"), row.names = FALSE, sep = "\t", quote = FALSE)

  cat("[3/3] Exporting canonical tokens table...\n")
  tokens_output <- file.path(output_dir, "tokens.tsv")
  utils::write.table(tokens_df, file = tokens_output, row.names = FALSE, sep = "\t", quote = FALSE)

  return(tokens_df)

}
