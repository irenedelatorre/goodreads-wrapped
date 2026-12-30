# Goodreads does not provide a structured author-gender field. This helper
# reads linked Goodreads author pages and book descriptions for pronouns,
# gendered wording, and birthplace details.

create_author_gender_csv <- function(
    master_path = "output/goodreads_progress_logs.csv",
    output_path = file.path(dirname(master_path), "goodreads_book_authors_info.csv"),
    page_wait = 1) {
  if (!file.exists(master_path)) {
    stop("Master CSV not found: ", master_path)
  }

  master <- readr::read_csv(
    master_path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
  if (!"author" %in% names(master)) {
    stop("Master CSV must contain an `author` column: ", master_path)
  }

  get_master_col <- function(name) {
    if (name %in% names(master)) master[[name]] else rep(NA_character_, nrow(master))
  }
  absolute_url <- function(x) {
    if (is.na(x) || !nzchar(x)) return(NA_character_)
    if (grepl("^https?://", x, ignore.case = TRUE)) x else paste0("https://www.goodreads.com", x)
  }
  read_browser_page <- function(url) {
    if (exists("remDr", inherits = TRUE) && exists("retry_nav", inherits = TRUE)) {
      tryCatch({
        retry_nav(url)
        Sys.sleep(page_wait)
        xml2::xml_root(xml2::read_html(remDr$getPageSource()[[1]], quiet = TRUE))
      }, error = function(e) NULL)
    } else {
      NULL
    }
  }
  read_page <- function(url) {
    doc <- tryCatch(xml2::read_html(url, quiet = TRUE), error = function(e) NULL)
    if (!is.null(doc)) return(xml2::xml_root(doc))
    read_browser_page(url)
  }

  split_authors <- function(value) {
    if (is.na(value) || !nzchar(stringr::str_trim(value))) return(character())
    names <- stringr::str_split(value, "\\s*;\\s*")[[1]]
    names <- stringr::str_squish(names)
    unique(names[!is.na(names) & nzchar(names)])
  }
  split_urls <- function(value) {
    if (is.na(value) || !nzchar(stringr::str_trim(value))) return(character())
    urls <- stringr::str_split(value, "\\s*;\\s*")[[1]]
    urls <- stringr::str_squish(urls)
    urls <- urls[!is.na(urls) & nzchar(urls)]
    vapply(urls, absolute_url, character(1))
  }

  # Expand the Goodreads author field into one row per book-author pair.
  books <- lapply(seq_len(nrow(master)), function(i) {
    author_names <- split_authors(get_master_col("author")[[i]])
    if (!length(author_names)) return(NULL)
    profile_urls <- split_urls(get_master_col("author_profile_urls")[[i]])
    if (length(profile_urls) < length(author_names)) {
      profile_urls <- c(profile_urls, rep(NA_character_, length(author_names) - length(profile_urls)))
    }
    tibble::tibble(
      review_id = get_master_col("review_id")[[i]],
      title = get_master_col("title")[[i]],
      book_url = get_master_col("book_url")[[i]],
      author = author_names,
      author_key = stringr::str_to_lower(author_names),
      author_profile_url = profile_urls[seq_along(author_names)]
    )
  })
  empty_books <- tibble::tibble(
    review_id = character(), title = character(), book_url = character(),
    author = character(), author_key = character(), author_profile_url = character()
  )
  book_authors <- dplyr::distinct(
    dplyr::bind_rows(c(list(empty_books), books)),
    review_id, author_key, .keep_all = TRUE
  )

  # Shelf rows contain both author names and profile links. Use those first;
  # only inspect a book page for authors whose link was not present in the row.
  unresolved_authors <- dplyr::filter(
    book_authors,
    is.na(author_profile_url) | !nzchar(author_profile_url),
    !is.na(book_url), nzchar(book_url)
  )
  candidate_books <- dplyr::distinct(unresolved_authors, author_key, .keep_all = TRUE)
  book_urls <- unique(stats::na.omit(candidate_books$book_url))
  if (length(book_urls)) {
    message(">> Looking for missing author profiles on ", length(book_urls), " book pages...")
  }
  author_links <- lapply(seq_along(book_urls), function(i) {
    book_url <- book_urls[[i]]
    if (i %% 10L == 0L) message(sprintf(".. book pages %d/%d", i, length(book_urls)))
    Sys.sleep(page_wait)
    doc <- read_page(book_url)
    if (is.null(doc)) return(NULL)

    links <- rvest::html_elements(doc, "a[href*='/author/show/']")
    if (!length(links)) {
      doc <- read_browser_page(book_url)
      if (!is.null(doc)) links <- rvest::html_elements(doc, "a[href*='/author/show/']")
    }
    if (!length(links)) return(NULL)
    href <- rvest::html_attr(links, "href")
    names <- stringr::str_squish(rvest::html_text2(links))
    keep <- !is.na(href) & nzchar(href) & !is.na(names) & nzchar(names)
    if (!any(keep)) return(NULL)

    tibble::tibble(
      book_url = book_url,
      linked_author = names[keep],
      author_key = stringr::str_to_lower(names[keep]),
      author_profile_url = vapply(href[keep], absolute_url, character(1))
    )
  })
  empty_author_links <- tibble::tibble(
    book_url = character(), linked_author = character(),
    author_key = character(), author_profile_url = character()
  )
  author_links <- dplyr::distinct(
    dplyr::bind_rows(c(list(empty_author_links), author_links)),
    book_url, author_key, .keep_all = TRUE
  )

  book_authors <- dplyr::left_join(
    book_authors,
    dplyr::select(author_links, book_url, author_key, author_profile_url),
    by = c("book_url", "author_key"),
    suffix = c("", "_found")
  )
  if ("author_profile_url_found" %in% names(book_authors)) {
    book_authors$author_profile_url <- dplyr::coalesce(
      book_authors$author_profile_url,
      book_authors$author_profile_url_found
    )
    book_authors$author_profile_url_found <- NULL
  }

  # Extract the profile biography and structured birthplace, avoiding reviews.
  read_author_page <- function(url) {
    empty_page <- list(
      bio = NA_character_,
      born_in = NA_character_,
      born_evidence = NA_character_
    )
    if (is.na(url) || !nzchar(url)) return(empty_page)
    doc <- read_page(url)
    if (is.null(doc)) return(empty_page)

    extract_fields <- function(doc) {
      bio_nodes <- rvest::html_elements(
        doc,
        paste(
          "span[id^='freeTextauthor'], span[id^='freeTextlong'],",
          ".aboutAuthorInfo, [itemprop='description'],",
          "[data-testid*='authorBio'], .authorProfileBio"
        )
      )
      bio <- if (length(bio_nodes)) {
        bio_parts <- stringr::str_squish(rvest::html_text2(bio_nodes))
        bio_parts <- bio_parts[!is.na(bio_parts) & nzchar(bio_parts)]
        bio_text <- paste(bio_parts, collapse = " ")
        bio_text <- stringr::str_remove_all(
          bio_text,
          stringr::regex("\\bedit\\s+data\\b", ignore_case = TRUE)
        )
        bio_text <- stringr::str_squish(bio_text)
        if (nzchar(bio_text)) bio_text else NA_character_
      } else {
        NA_character_
      }

      born_nodes <- rvest::html_elements(
        doc,
        xpath = paste0(
          "//div[contains(@class,'dataItem')][",
          ".//div[contains(@class,'dataTitle') and normalize-space()='Born']",
          "]//div[contains(@class,'dataValue')]",
          " | //dt[normalize-space()='Born']/following-sibling::dd[1]",
          " | //*[normalize-space(.)='Born']/following-sibling::*[1]",
          " | //*[normalize-space(.)='Born']/parent::*/following-sibling::*[1]",
          " | //*[self::dt or self::div or self::span or self::b or self::strong]",
          "[normalize-space()='Born']/following-sibling::*[1]",
          " | //*[self::dt or self::div or self::span or self::b or self::strong]",
          "[normalize-space()='Born']/parent::*/following-sibling::*[1]",
          " | //b[normalize-space()='Born']/parent::*",
          " | //strong[normalize-space()='Born']/parent::*"
        )
      )
      born_values <- if (length(born_nodes)) {
        stringr::str_squish(rvest::html_text2(born_nodes))
      } else {
        character()
      }
      born_values <- born_values[nzchar(born_values)]
      born_values <- stringr::str_remove(
        born_values,
        stringr::regex("^Born\\s*", ignore_case = TRUE)
      )
      born_values <- stringr::str_remove(
        born_values,
        stringr::regex("^in\\s+", ignore_case = TRUE)
      )
      born_values <- stringr::str_squish(born_values)
      born_values <- born_values[nzchar(born_values)]
      born_value <- if (length(born_values)) born_values[[1]] else NA_character_
      if (!is.na(born_value)) {
        born_value <- stringr::str_squish(born_value)
      }

      list(
        bio = if (!is.na(bio) && nzchar(bio)) bio else NA_character_,
        born_in = if (!is.na(born_value) && nzchar(born_value)) born_value else NA_character_,
        born_evidence = if (!is.na(born_value) && nzchar(born_value)) {
          paste("Born in", born_value)
        } else {
          NA_character_
        }
      )
    }

    fields <- extract_fields(doc)
    if (is.na(fields$bio) || is.na(fields$born_in)) {
      doc_browser <- read_browser_page(url)
      if (!is.null(doc_browser)) {
        browser_fields <- extract_fields(doc_browser)
        fields$bio <- dplyr::coalesce(fields$bio, browser_fields$bio)
        fields$born_in <- dplyr::coalesce(fields$born_in, browser_fields$born_in)
        fields$born_evidence <- dplyr::coalesce(
          fields$born_evidence,
          browser_fields$born_evidence
        )
      }
    }
    fields
  }

  classify_bio <- function(bio) {
    empty <- list(author_gender = NA_character_, gender_evidence = NA_character_,
                  gender_source = NA_character_)
    if (is.na(bio) || !nzchar(bio)) return(empty)

    # Explicit pronoun forms, including several common language labels.
    pronoun_patterns <- list(
      she = c(
        "\\bshe\\s*/\\s*her(?:\\s*/\\s*hers)?\\b",
        "\\bpronouns?\\s*[:：]\\s*she\\b",
        "\\bpronombres?\\s*[:：]\\s*ella\\b",
        "\\bpronoms?\\s*[:：]\\s*elle\\b",
        "\\bpronomes?\\s*[:：]\\s*ela\\b",
        "\\bpronomi\\s*[:：]\\s*lei\\b",
        "\\bpronomen\\s*[:：]\\s*sie\\b",
        "\\b(?:ella|ela|lei)\\s*/\\s*(?:ella|ela|lei)\\b"
      ),
      he = c(
        "\\bhe\\s*/\\s*him(?:\\s*/\\s*his)?\\b",
        "\\bpronouns?\\s*[:：]\\s*he\\b",
        "\\bpronombres?\\s*[:：]\\s*(?:él|el)\\b",
        "\\bpronoms?\\s*[:：]\\s*il\\b",
        "\\bpronomes?\\s*[:：]\\s*ele\\b",
        "\\bpronomi\\s*[:：]\\s*lui\\b",
        "\\bpronomen\\s*[:：]\\s*er\\b",
        "\\b(?:él|el|il|ele|lui|er)\\s*/\\s*(?:él|el|il|ele|lui|er)\\b"
      ),
      they = c(
        "\\bthey\\s*/\\s*them(?:\\s*/\\s*theirs?)?\\b",
        "\\bpronouns?\\s*[:：]\\s*they\\b",
        "\\bpronombres?\\s*[:：]\\s*elle\\b",
        "\\bpronoms?\\s*[:：]\\s*iel\\b",
        "\\bpronomes?\\s*[:：]\\s*elu\\b",
        "\\b(?:elle|iel|elu)\\s*/\\s*(?:elle|iel|elu)\\b",
        "\\bpronomi\\s*[:：]\\s*loro\\b",
        "\\bpronomen\\s*[:：]\\s*dey\\b"
      )
    )
    found <- character()
    evidence <- character()
    for (label in names(pronoun_patterns)) {
      for (pattern in pronoun_patterns[[label]]) {
        hits <- stringr::str_extract_all(bio, stringr::regex(pattern, ignore_case = TRUE))[[1]]
        if (length(hits)) {
          found <- c(found, label)
          evidence <- c(evidence, hits)
        }
      }
    }
    found <- unique(found)
    if (length(found)) {
      return(list(
        author_gender = paste(found, collapse = "; "),
        gender_evidence = paste(unique(evidence), collapse = "; "),
        gender_source = "explicit pronouns in Goodreads bio"
      ))
    }

    # Goodreads bios often use ordinary pronouns instead of a pronoun label.
    # Require multiple cues and a clear winner to avoid guessing from one word.
    frequency_patterns <- list(
      she = "\\b(?:she|her|hers|herself)\\b",
      he = "\\b(?:he|him|his|himself)\\b",
      they = "\\b(?:they|them|their|theirs|themself|themselves)\\b"
    )
    frequencies <- vapply(frequency_patterns, function(pattern) {
      length(stringr::str_extract_all(
        bio, stringr::regex(pattern, ignore_case = TRUE)
      )[[1]])
    }, integer(1))
    if (max(frequencies) >= 2L && sum(frequencies == max(frequencies)) == 1L) {
      label <- names(frequencies)[which.max(frequencies)]
      hits <- stringr::str_extract_all(
        bio, stringr::regex(frequency_patterns[[label]], ignore_case = TRUE)
      )[[1]]
      return(list(
        author_gender = label,
        gender_evidence = paste(unique(hits), collapse = "; "),
        gender_source = "repeated pronouns in Goodreads bio"
      ))
    }

    # Gendered self-descriptions used in Spanish and Portuguese bios.
    # Search feminine forms first so "lectora" is never read as "lector".
    gendered_terms <- list(
      she = c("lectora", "autora", "escritora", "leitora", "escritora"),
      he = c("lector", "autor", "escritor", "leitor")
    )
    for (label in names(gendered_terms)) {
      pattern <- paste0("\\b(?:", paste(gendered_terms[[label]], collapse = "|"), ")\\b")
      hit <- stringr::str_extract(bio, stringr::regex(pattern, ignore_case = TRUE))
      if (!is.na(hit)) {
        return(list(
          author_gender = label,
          gender_evidence = hit,
          gender_source = "gendered self-description in Goodreads bio"
        ))
      }
    }
    empty
  }

  profile_urls <- unique(stats::na.omit(book_authors$author_profile_url))
  message(">> Reading Goodreads author bios for ", length(profile_urls), " profiles...")
  author_page_cache <- stats::setNames(
    lapply(seq_along(profile_urls), function(i) {
      url <- profile_urls[[i]]
      if (i %% 10L == 0L) message(sprintf(".. author bios %d/%d", i, length(profile_urls)))
      Sys.sleep(page_wait)
      read_author_page(url)
    }),
    profile_urls
  )
  book_authors$author_bio <- vapply(
    book_authors$author_profile_url,
    function(url) {
      if (is.na(url) || !url %in% names(author_page_cache)) {
        NA_character_
      } else {
        author_page_cache[[url]]$bio
      }
    },
    character(1)
  )
  book_authors$author_born_in <- vapply(
    book_authors$author_profile_url,
    function(url) {
      if (is.na(url) || !url %in% names(author_page_cache)) {
        NA_character_
      } else {
        author_page_cache[[url]]$born_in
      }
    },
    character(1)
  )
  book_authors$author_born_evidence <- vapply(
    book_authors$author_profile_url,
    function(url) {
      if (is.na(url) || !url %in% names(author_page_cache)) {
        NA_character_
      } else {
        author_page_cache[[url]]$born_evidence
      }
    },
    character(1)
  )

  cues <- lapply(book_authors$author_bio, classify_bio)
  book_authors$author_gender <- vapply(cues, `[[`, character(1), "author_gender")
  book_authors$gender_evidence <- vapply(cues, `[[`, character(1), "gender_evidence")
  book_authors$gender_source <- vapply(cues, `[[`, character(1), "gender_source")
  book_authors$gender_source_url <- book_authors$author_profile_url
  book_authors$author_born_source_url <- book_authors$author_profile_url

  # A sparse author profile may not contain pronouns or birthplace. Use one
  # book description for unresolved authors and record the book URL as evidence.
  unresolved_gender <- is.na(book_authors$author_gender) | !nzchar(book_authors$author_gender)
  description_candidates <- dplyr::distinct(
    dplyr::filter(book_authors, unresolved_gender,
                  !is.na(book_url), nzchar(book_url)),
    author_key, .keep_all = TRUE
  )
  if (nrow(description_candidates)) {
    message(">> Checking descriptions for gendered author references from ",
            nrow(description_candidates), " books...")
  }
  descriptions <- stats::setNames(
    lapply(seq_len(nrow(description_candidates)), function(i) {
      if (i %% 10L == 0L) {
        message(sprintf(".. book descriptions %d/%d", i, nrow(description_candidates)))
      }
      Sys.sleep(page_wait)
      meta <- safe_metadata(description_candidates$book_url[[i]])
      meta$description %||% NA_character_
    }),
    description_candidates$author_key
  )
  classify_book_description <- function(description) {
    if (is.na(description) || !nzchar(description)) return(NULL)
    patterns <- list(
      she = "\\b(?:la|una)\\s+(?:autora|escritora|lectora)\\b",
      he = "\\b(?:el|un)\\s+(?:autor|escritor|lector)\\b"
    )
    hits <- lapply(patterns, function(pattern) {
      stringr::str_extract(description, stringr::regex(pattern, ignore_case = TRUE))
    })
    found <- names(hits)[!vapply(hits, function(x) is.na(x), logical(1))]
    if (length(found) != 1L) return(NULL)
    label <- found[[1]]
    list(author_gender = label, gender_evidence = hits[[label]],
         gender_source = "gendered reference in Goodreads book description")
  }
  for (i in seq_len(nrow(book_authors))) {
    if (!is.na(book_authors$author_gender[[i]]) && nzchar(book_authors$author_gender[[i]])) next
    key <- book_authors$author_key[[i]]
    if (is.na(key) || !key %in% names(descriptions)) next
    cue <- classify_book_description(descriptions[[key]])
    if (is.null(cue)) next
    book_authors$author_gender[[i]] <- cue$author_gender
    book_authors$gender_evidence[[i]] <- cue$gender_evidence
    book_authors$gender_source[[i]] <- cue$gender_source
    book_authors$gender_source_url[[i]] <- book_authors$book_url[[i]]
  }

  # Preserve prior curated values when a profile is unavailable or has no cue.
  legacy_output_path <- file.path(dirname(master_path), "goodreads_book_authors_gender.csv")
  existing_output_path <- if (file.exists(output_path)) {
    output_path
  } else if (file.exists(legacy_output_path)) {
    legacy_output_path
  } else {
    NULL
  }
  if (!is.null(existing_output_path)) {
    old <- readr::read_csv(
      existing_output_path,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE
    )
    if ("author_key" %in% names(old)) {
      preserve_cols <- c("author_key", "author_gender", "gender_evidence",
                         "gender_source", "gender_source_url", "author_profile_url",
                         "author_born_in", "author_born_evidence",
                         "author_born_source_url")
      for (nm in setdiff(preserve_cols, names(old))) old[[nm]] <- NA_character_
      curated <- dplyr::select(old, dplyr::all_of(preserve_cols))
      curated <- dplyr::filter(
        curated,
        !is.na(author_key), nzchar(author_key),
        dplyr::if_any(
          dplyr::all_of(setdiff(preserve_cols, "author_key")),
          ~ !is.na(.x) & nzchar(stringr::str_trim(.x))
        )
      )
      curated <- dplyr::distinct(curated, author_key, .keep_all = TRUE)
      book_authors <- dplyr::left_join(
        book_authors,
        dplyr::rename_with(curated, ~ paste0(.x, "_saved"), -author_key),
        by = "author_key"
      )
      for (nm in setdiff(preserve_cols, "author_key")) {
        saved <- paste0(nm, "_saved")
        book_authors[[nm]] <- dplyr::coalesce(book_authors[[nm]], book_authors[[saved]])
      }
      book_authors <- dplyr::select(
        book_authors,
        -dplyr::all_of(paste0(setdiff(preserve_cols, "author_key"), "_saved"))
      )
    }
  }

  output_cols <- c(
    "review_id", "title", "book_url", "author", "author_key",
    "author_profile_url", "author_gender", "author_bio", "gender_evidence",
    "gender_source", "gender_source_url", "author_born_in",
    "author_born_evidence", "author_born_source_url"
  )
  for (nm in setdiff(output_cols, names(book_authors))) {
    book_authors[[nm]] <- NA_character_
  }
  book_authors <- dplyr::arrange(
    dplyr::select(book_authors, dplyr::all_of(output_cols)), author, title
  )

  dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(book_authors, output_path, na = "")
  message("Author gender CSV saved to: ", normalizePath(output_path))
  invisible(output_path)
}
