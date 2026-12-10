# Module document parser

suppressPackageStartupMessages({
    library(dplyr)
    library(tibble)
})

parse_documents_to_paragraphs <- function(directory, data_table_path) {

    if (!file.exists(data_table_path)) {
        stop(paste("ERROR [Parser]: Metadata table not found at:", data_table_path))
    }

    # # Read the metadata table with document paths and dates
    # data_table <- read.table(data_table_path, sep = "\t", header = FALSE, col.names = c("document", "date"), stringsAsFactors = FALSE)
    # data_table$date <- gsub("/", "-", data_table$date)

    # # Normaliztion of document names with clean.R functions
    # data_table$origin_document <- basename(data_table$document)
    # data_table$document <- sapply(data_table$origin_document, normalize_document_name)

    # # Initialize empty tibble to store paragraphs
    # # infoText <- tibble(document = character(), date = character(), paragraph_id = numeric(), text = character())

    # documents_list <- vector(mode = "list", length = nrow(data_table))

    # Read metadata table with document paths and dates
  metadata_df <- read.table(data_table_path, sep = "\t", header = FALSE, col.names = c("document", "date"), stringsAsFactors = FALSE)
  metadata_df$date <- gsub("/", "-", metadata_df$date)
  metadata_df$origin_file <- basename(metadata_df$document)

  raw_doc_ids <- vapply(metadata_df$origin_file, normalize_document_name, FUN.VALUE = character(1))
  valid_ids <- !is.na(raw_doc_ids) & nzchar(raw_doc_ids)
  if (any(valid_ids)) {
    raw_doc_ids[valid_ids] <- make.unique(raw_doc_ids[valid_ids], sep = "_")
  }
  metadata_df$doc_id <- raw_doc_ids

  documents_list <- vector(mode = "list", length = nrow(metadata_df))

for (i in seq_len(nrow(metadata_df))) {
    file_path <- file.path(directory, metadata_df$origin_file[i])

    if (!file.exists(file_path)) {
      message("File not found, skipping: ", file_path)
      next
    }

    raw_lines <- readLines(file_path, warn = FALSE)
    if (length(raw_lines) == 0L) {
      message("Empty file, skipping: ", file_path)
      next
    }

    clean_lines <- normalize_encoding(raw_lines)
    non_empty_lines <- clean_lines[!is.na(clean_lines) & nzchar(trimws(clean_lines))]

    if (length(non_empty_lines) == 0L) {
      message("File has no non-empty paragraphs, skipping: ", file_path)
      next
    }

    # Prevent tabs or line breaks inside text from breaking TSV export
    sanitized_text <- gsub("[\t\r\n]+", " ", non_empty_lines, perl = TRUE)
    paragraph_ids <- seq_along(sanitized_text)
    doc_name <- metadata_df$doc_id[i]

    doc_tibble <- tibble(
      para_id = paste0(doc_name, "_p", paragraph_ids),
      document = doc_name,
      original_file = metadata_df$origin_file[i],
      date = as.character(metadata_df$date[i]),
      paragraph_id = paragraph_ids,
      text = sanitized_text
    )

    documents_list[[i]] <- doc_tibble
  }

  parsed_df <- bind_rows(documents_list)

  if (nrow(parsed_df) > 0L) {
    parsed_df <- parsed_df %>%
      mutate(
        document = factor(document, levels = unique(document)),
        date = factor(date, levels = unique(date))
      )
  }

  return(parsed_df)
}

#     # Loop per document to read and parse into paragraphs
#     # for (i in seq_along(data_table$origin_document)) {
#     for (i in seq_len(nrow(data_table))) {
#         file_path <- file.path(directory, data_table$origin_document[i])
    
#         if (!file.exists(file_path)) {
#             message("Don't find the file: ", file_path) # Don't find the file, skip to next
#             next
#         }
    
#         speech <- readLines(file_path, warn = FALSE, encoding = "UTF-8")
        
#         if (length(speech) == 0) {
#             message("File empty: ", file_path)
#             next
#         }
        
#         if (any(is.na(speech))) {
#             message("Line with NA in: ", file_path)
#             speech <- na.omit(speech)
#         }
    
#     # Create cleaned tibble for the current document
#         # temporal <- tibble(document = data_table$document[i], date = as.character(data_table$date[i]), paragraph_id = seq_along(speech), text = speech)
#         temporal <- tibble(para_id = paste0(data_table$document[i], "_p", seq_along(speech)),document = data_table$document[i], original_file = data_table$origin_document[i], date = as.character(data_table$date[i]), paragraph_id = seq_along(speech), text = speech)
    
#     # infoText <- bind_rows(infoText, temporal)
#         documents_list[[i]] <- temporal
#     }
#     # Merge all documents into a single tibble
#     infoText <- bind_rows(documents_list)

#     # Force factors with correct levels
#     infoText <- infoText %>%
#         mutate(document = factor(document, levels = unique(document)), date = factor(date, levels = unique(date)))

#     return(infoText)
# }