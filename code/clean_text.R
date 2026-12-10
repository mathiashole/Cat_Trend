# Module for cleaning text data, such as removing punctuation, converting to lowercase, etc.

library(stringr)

# normalize_encoding <- function(text) {
#     text <- iconv(text, from = "", to = "UTF-8", sub = "")

#     return(text)
# }

normalize_encoding <- function(text) {
  if (is.null(text) || length(text) == 0L) {
    return(character(0))
  }

  out <- as.character(text)
  na_orig <- is.na(out)

  # 1. Try UTF-8 first (validating existing UTF-8 bytes)
  conv <- iconv(out, from = "UTF-8", to = "UTF-8", sub = NA_character_)

  # 2. Fallback to Windows-1252 for remaining invalid/non-UTF-8 entries
  need_fix <- !na_orig & is.na(conv)
  if (any(need_fix)) {
    conv[need_fix] <- iconv(out[need_fix], from = "Windows-1252", to = "UTF-8", sub = NA_character_)
  }

  # 3. Fallback to Latin-1
  need_fix <- !na_orig & is.na(conv)
  if (any(need_fix)) {
    conv[need_fix] <- iconv(out[need_fix], from = "latin1", to = "UTF-8", sub = NA_character_)
  }

  # 4. Last-resort system encoding with space replacement for unconvertible bytes
  need_fix <- !na_orig & is.na(conv)
  if (any(need_fix)) {
    conv[need_fix] <- iconv(out[need_fix], from = "", to = "UTF-8", sub = " ")
  }

  # 5. Normalize Unicode composition (NFC) and strip non-printable control characters
  valid_idx <- !is.na(conv)
  if (any(valid_idx)) {
    conv[valid_idx] <- stringi::stri_trans_nfc(conv[valid_idx])
    conv[valid_idx] <- gsub("[\\x00-\\x08\\x0B\\x0C\\x0E-\\x1F\\x7F]", "", conv[valid_idx], perl = TRUE)
  }

  return(conv)
}

# remove_accents <- function(text) {
#     if (is.na(text) || text == "") return(text)
#     cleaned <- iconv(text, to = "ASCII//TRANSLIT")

#     return(cleaned)
# }

remove_accents <- function(text) {
  if (is.null(text) || length(text) == 0L) {
    return(character(0))
  }

  out <- as.character(text)
  valid <- !is.na(out) & nzchar(out)
  if (!any(valid)) {
    return(out)
  }

  # Vectorized NFC normalization and ICU Latin-ASCII transliteration
  nfc_vec <- stringi::stri_trans_nfc(out[valid])
  ascii_vec <- stringi::stri_trans_general(nfc_vec, "Latin-ASCII")

  # Fallback for any remaining non-ASCII characters
  fallback_vec <- iconv(ascii_vec, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  still_na <- is.na(fallback_vec)
  if (any(still_na)) {
    fallback_vec[still_na] <- gsub("[^\\x20-\\x7E]", "", ascii_vec[still_na], perl = TRUE)
  }

  out[valid] <- fallback_vec
  return(out)
}

# Normalize plural forms to singular (e.g., "gatos" -> "gato", "peces" -> "pez")
normalize_document_name <- function(name) {
    if (is.na(name) || name == "") return(NA_character_)

    #name <- basename(name)
    name <- tolower(name)
    name <- tools::file_path_sans_ext(name) # Remove extension txt, csv, etc.
    name <- remove_accents(name)
    #name <- gsub("[^a-z]", " ", name) # Change non-letters to space
    name <- gsub("[^a-z0-9]+", "_", name)
    name <- gsub("^_|_$", "", name)
    words <- unlist(strsplit(name, "\\s+")) # Split by spaces
    words <- words[nchar(words) > 2] # Filter out short words (2 or fewer characters)

    if (length(words) == 0) return(NA_character_)

    # Keep the longest word as the normalized name
    longest_word <- words[which.max(nchar(words))]

    return(longest_word)
}

# normalize_document_name <- function(name) {
#   if (is.na(name) || !nzchar(trimws(name))) {
#     return(NA_character_)
#   }

#   clean_name <- normalize_encoding(name)
#   clean_name <- basename(clean_name)
#   clean_name <- tolower(clean_name)
#   clean_name <- tools::file_path_sans_ext(clean_name)
#   clean_name <- remove_accents(clean_name)
#   clean_name <- gsub("[^a-z0-9]+", "_", clean_name, perl = TRUE)
#   clean_name <- gsub("^_+|_+$", "", clean_name, perl = TRUE)

#   if (!nzchar(clean_name)) {
#     return(NA_character_)
#   }

#   return(clean_name)
# }

# Usful for removing noise before tokenizing or generating embeddings
# clean_general_text <- function(text) {
#     if (is.na(text) || text == "") return(text)

#     text <- tolower(text)
#     text <- remove_accents(text)
#     text <- gsub("[^a-z0-9\\s]", " ", text) # Keep letters, numbers and spaces
#     text <- str_squish(text) # Remove extra spaces

#     return(text)
# }
clean_general_text <- function(text, strip_accents = TRUE) {
  if (is.na(text) || !nzchar(trimws(text))) {
    return("")
  }

  out <- normalize_encoding(text)
  out <- tolower(out)

  if (isTRUE(strip_accents)) {
    out <- remove_accents(out)
  }

  # Keep letters, numbers, and spaces; collapse extra whitespace
  out <- gsub("[^a-z0-9\\s]", " ", out, perl = TRUE)
  return(stringr::str_squish(out))
}