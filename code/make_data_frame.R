library(xml2)
library(tidyverse)
library(janitor)

get_canonical_order <- function() {
  c(
    "Genesis", "Exodus", "Leviticus", "Numbers", "Deuteronomy",
    "Joshua", "Judges", "Samuel_1", "Samuel_2",
    "Kings_1", "Kings_2", "Isaiah", "Jeremiah", "Ezekiel",
    "Hosea", "Joel", "Amos", "Obadiah", "Jonah", "Micah",
    "Nahum", "Habakkuk", "Zephaniah", "Haggai", "Zechariah", "Malachi",
    "Psalms", "Proverbs", "Job", "Song_of_Songs", "Ruth",
    "Lamentations", "Ecclesiastes", "Esther", "Daniel",
    "Ezra", "Nehemiah", "Chronicles_1", "Chronicles_2"
  )
}

get_book_sections <- function() {
  list(
    Torah = c("Genesis", "Exodus", "Leviticus", "Numbers", "Deuteronomy"),
    Prophets = c(
      "Joshua", "Judges", "Samuel_1", "Samuel_2",
      "Kings_1", "Kings_2", "Isaiah", "Jeremiah", "Ezekiel",
      "Hosea", "Joel", "Amos", "Obadiah", "Jonah", "Micah",
      "Nahum", "Habakkuk", "Zephaniah", "Haggai", "Zechariah", "Malachi"
    ),
    Writings = c(
      "Psalms", "Proverbs", "Job", "Song_of_Songs", "Ruth",
      "Lamentations", "Ecclesiastes", "Esther", "Daniel",
      "Ezra", "Nehemiah", "Chronicles_1", "Chronicles_2"
    )
  )
}

list_xml_files <- function(folder, pattern = "\\.xml$") {
  list.files(folder, pattern = pattern, full.names = TRUE)
}

read_xml_document <- function(file_path) {
  read_xml(file_path)
}

get_book_name <- function(file_path, suffix_pattern = "\\.xml$") {
  str_remove(basename(file_path), suffix_pattern)
}

extract_word_text <- function(word_node) {
  xml_find_all(word_node, "./text()") %>%
    xml_text() %>%
    str_c(collapse = "")
}

extract_token_nodes <- function(parent_node) {
  xml_find_all(parent_node, ".//*[self::w or self::q or self::k]")
}

extract_note_codes <- function(token_node) {
  xml_find_all(token_node, "./x") %>%
    xml_text()
}

extract_node_number <- function(node, attribute_name = "n") {
  xml_attr(node, attribute_name) %>%
    as.integer()
}

empty_inline_note_rows <- function() {
  tibble(
    Book = character(),
    Chapter = integer(),
    Verse = integer(),
    Token_Index = integer(),
    Token_Type = character(),
    Token_Text = character(),
    Note_Code = character(),
    Note_Description = character()
  )
}

parse_note_lookup <- function(doc) {
  note_nodes <- xml_find_all(doc, "//notes/note[code]")
  note_codes <- xml_find_first(note_nodes, "./code") %>% xml_text()
  note_descriptions <- xml_find_first(note_nodes, "./note") %>% xml_text()
  setNames(note_descriptions, note_codes)
}

build_note_entry <- function(token_node, token_index, note_lookup) {
  note_codes <- extract_note_codes(token_node)

  if (length(note_codes) == 0) {
    return(character())
  }

  token_text <- extract_word_text(token_node)
  token_type <- xml_name(token_node)
  note_descriptions <- unname(note_lookup[note_codes])

  map2_chr(note_codes, note_descriptions, function(note_code, note_description) {
    str_glue(
      "token_{token_index}:{token_type}:{token_text}[{note_code}] {note_description}"
    )
  })
}

extract_inline_notes <- function(verse_node, note_lookup) {
  note_entries <- extract_token_nodes(verse_node) %>%
    imap(~ build_note_entry(.x, .y, note_lookup)) %>%
    flatten_chr()

  if (length(note_entries) == 0) {
    return(NA_character_)
  }

  str_c(note_entries, collapse = "; ")
}

build_inline_note_rows <- function(book_name, chapter_number, verse_number, token_node, token_index, note_lookup) {
  note_codes <- extract_note_codes(token_node)

  if (length(note_codes) == 0) {
    return(empty_inline_note_rows())
  }

  token_text <- extract_word_text(token_node)
  token_type <- xml_name(token_node)
  note_descriptions <- unname(note_lookup[note_codes])

  tibble(
    Book = book_name,
    Chapter = chapter_number,
    Verse = verse_number,
    Token_Index = token_index,
    Token_Type = token_type,
    Token_Text = token_text,
    Note_Code = note_codes,
    Note_Description = note_descriptions
  )
}

parse_verse_text <- function(verse_node) {
  xml_find_all(verse_node, ".//w") %>%
    map_chr(extract_word_text) %>%
    str_c(collapse = " ")
}

parse_verse_record <- function(book_name, chapter_number, verse_node, note_lookup) {
  tibble(
    Book = book_name,
    Chapter = chapter_number,
    Verse = extract_node_number(verse_node),
    Text = parse_verse_text(verse_node),
    Inline_Notes = extract_inline_notes(verse_node, note_lookup)
  )
}

parse_verse_inline_notes <- function(book_name, chapter_number, verse_node, note_lookup) {
  verse_number <- extract_node_number(verse_node)

  extract_token_nodes(verse_node) %>%
    imap(~ build_inline_note_rows(book_name, chapter_number, verse_number, .x, .y, note_lookup)) %>%
    bind_rows()
}

parse_book_chapter_records <- function(book_name, chapter_node, note_lookup) {
  chapter_number <- extract_node_number(chapter_node)

  xml_find_all(chapter_node, ".//v") %>%
    map_df(~ parse_verse_record(book_name, chapter_number, .x, note_lookup))
}

parse_book_chapter_inline_notes <- function(book_name, chapter_node, note_lookup) {
  chapter_number <- extract_node_number(chapter_node)

  xml_find_all(chapter_node, ".//v") %>%
    map_df(~ parse_verse_inline_notes(book_name, chapter_number, .x, note_lookup))
}

parse_book_xml <- function(file_path) {
  doc <- read_xml_document(file_path)
  note_lookup <- parse_note_lookup(doc)
  book_name <- get_book_name(file_path)

  xml_find_all(doc, "//c") %>%
    map_df(~ parse_book_chapter_records(book_name, .x, note_lookup))
}

parse_book_inline_notes <- function(file_path) {
  doc <- read_xml_document(file_path)
  note_lookup <- parse_note_lookup(doc)
  book_name <- get_book_name(file_path)

  xml_find_all(doc, "//c") %>%
    map_df(~ parse_book_chapter_inline_notes(book_name, .x, note_lookup))
}

parse_dh_verse <- function(verse_node, chapter_number) {
  tibble(
    Chapter = chapter_number,
    Verse = extract_node_number(verse_node),
    DH_Source = xml_attr(verse_node, "s")
  )
}

parse_dh_chapter <- function(chapter_node) {
  chapter_number <- extract_node_number(chapter_node)

  xml_find_all(chapter_node, ".//v") %>%
    map_df(~ parse_dh_verse(.x, chapter_number))
}

parse_dh_xml <- function(dh_file) {
  read_xml_document(dh_file) %>%
    xml_find_all("//c") %>%
    map_df(parse_dh_chapter)
}

append_book_name <- function(df, book_name) {
  df %>%
    mutate(Book = book_name)
}

parse_named_dh_xml <- function(dh_file) {
  book_name <- get_book_name(dh_file, "\\.DH\\.xml$")

  parse_dh_xml(dh_file) %>%
    append_book_name(book_name)
}

order_by_canonical <- function(df, canonical_order) {
  df %>%
    mutate(Book = factor(Book, levels = canonical_order, ordered = TRUE)) %>%
    arrange(Book, Chapter, Verse)
}

join_dh_sources <- function(tanach_df, dh_df) {
  tanach_df %>%
    left_join(dh_df, by = c("Book", "Chapter", "Verse"))
}

parse_all_books <- function(books_folder) {
  list_xml_files(books_folder) %>%
    map_df(parse_book_xml)
}

parse_all_inline_notes <- function(books_folder) {
  list_xml_files(books_folder) %>%
    map_df(parse_book_inline_notes) %>%
    clean_names()
}

parse_all_dh <- function(dh_folder) {
  list_xml_files(dh_folder) %>%
    map_df(parse_named_dh_xml)
}

assign_section <- function(book_name, book_sections) {
  case_when(
    book_name %in% book_sections$Torah ~ "Torah",
    book_name %in% book_sections$Prophets ~ "Prophets",
    book_name %in% book_sections$Writings ~ "Writings",
    TRUE ~ NA_character_
  )
}

add_section_label <- function(tanach_df, book_sections) {
  tanach_df %>%
    mutate(section = assign_section(Book, book_sections))
}

normalize_text <- function(text) {
  stringi::stri_trans_nfc(text)
}

strip_hebrew_marks <- function(text) {
  str_remove_all(text, "[\u0591-\u05C7\u05BE\u05F3\u05F4]")
}

remove_markings <- function(tanach_df) {
  tanach_df %>%
    mutate(
      text_normalized = normalize_text(Text),
      text_without_marks = strip_hebrew_marks(text_normalized)
    )
}

select_tanach_columns <- function(tanach_df) {
  tanach_df %>%
    clean_names() %>%
    select(section, book, chapter, verse, text, text_without_marks, inline_notes, dh_source)
}

build_tanach_with_dh <- function(books_folder, dh_folder, canonical_order) {
  parse_all_books(books_folder) %>%
    order_by_canonical(canonical_order) %>%
    join_dh_sources(parse_all_dh(dh_folder))
}

build_tanach_df <- function(books_folder, dh_folder, canonical_order, book_sections) {
  build_tanach_with_dh(books_folder, dh_folder, canonical_order) %>%
    add_section_label(book_sections) %>%
    remove_markings() %>%
    select_tanach_columns()
}

build_project_outputs <- function(
  books_folder = "books",
  dh_folder = "dh_files",
  canonical_order = get_canonical_order(),
  book_sections = get_book_sections()
) {
  list(
    tanach_df = build_tanach_df(books_folder, dh_folder, canonical_order, book_sections),
    tanach_inline_notes = parse_all_inline_notes(books_folder)
  )
}

write_project_outputs <- function(
  books_folder = "books",
  dh_folder = "dh_files",
  canonical_order = get_canonical_order(),
  book_sections = get_book_sections(),
  tanach_output_path = "processed_data/tidy_tanach.rds",
  inline_notes_output_path = "processed_data/tanach_inline_notes.rds"
) {
  outputs <- build_project_outputs(
    books_folder = books_folder,
    dh_folder = dh_folder,
    canonical_order = canonical_order,
    book_sections = book_sections
  )

  write_rds(outputs$tanach_df, tanach_output_path)
  write_rds(outputs$tanach_inline_notes, inline_notes_output_path)

  invisible(outputs)
}

if (sys.nframe() == 0) {
  write_project_outputs()
}
