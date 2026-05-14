source("code/make_data_frame.R")

assert_true <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

assert_identical_scalar <- function(actual, expected, message) {
  if (!identical(actual, expected)) {
    stop(
      paste0(message, "\nExpected: ", expected, "\nActual:   ", actual),
      call. = FALSE
    )
  }
}

assert_equal_nrow <- function(df, expected, message) {
  assert_identical_scalar(as.integer(nrow(df)), as.integer(expected), message)
}

write_lines_utf8 <- function(path, lines) {
  writeLines(lines, path, useBytes = TRUE)
}

temp_root <- tempfile("tanach-tests-")
dir.create(temp_root)
books_dir <- file.path(temp_root, "books")
dh_dir <- file.path(temp_root, "dh")
dir.create(books_dir)
dir.create(dh_dir)

book_xml <- c(
  "<Tanach>",
  "  <tanach>",
  "    <book>",
  "      <c n=\"1\">",
  "        <v n=\"1\">",
  "          <w>בְּ<x>t</x>רֵאשִׁ֖ית</w>",
  "          <w>בָּרָ֣א</w>",
  "        </v>",
  "        <v n=\"2\">",
  "          <k>כתיב</k>",
  "          <q>קֽ<x>q</x>רא</q>",
  "          <w>אֱלֹהִ֑ים</w>",
  "        </v>",
  "      </c>",
  "    </book>",
  "  </tanach>",
  "  <notes>",
  "    <note><code>t</code><note>Transcription uncertain.</note></note>",
  "    <note><code>q</code><note>Qere note.</note></note>",
  "  </notes>",
  "</Tanach>"
)

second_book_xml <- c(
  "<Tanach>",
  "  <tanach>",
  "    <book>",
  "      <c n=\"1\">",
  "        <v n=\"1\">",
  "          <w>וְאֵ֥לֶּה</w>",
  "          <w>שְׁמוֹת֙</w>",
  "        </v>",
  "      </c>",
  "    </book>",
  "  </tanach>",
  "  <notes>",
  "    <note><code>t</code><note>Transcription uncertain.</note></note>",
  "    <note><code>q</code><note>Qere note.</note></note>",
  "  </notes>",
  "</Tanach>"
)

dh_xml <- c(
  "<Tanach>",
  "  <book>",
  "    <c n=\"1\">",
  "      <v n=\"1\" s=\"P\"/>",
  "      <v n=\"2\" s=\"J\"/>",
  "    </c>",
  "  </book>",
  "</Tanach>"
)

genesis_fixture <- file.path(books_dir, "Genesis.xml")
exodus_fixture <- file.path(books_dir, "Exodus.xml")
genesis_dh_fixture <- file.path(dh_dir, "Genesis.DH.xml")

write_lines_utf8(genesis_fixture, book_xml)
write_lines_utf8(exodus_fixture, second_book_xml)
write_lines_utf8(genesis_dh_fixture, dh_xml)

canonical_order <- c("Genesis", "Exodus")
book_sections <- list(
  Torah = c("Genesis", "Exodus"),
  Prophets = character(),
  Writings = character()
)

assert_true("Genesis" %in% get_canonical_order(), "Canonical order should include Genesis.")
assert_identical_scalar(get_book_sections()$Torah[[1]], "Genesis", "Torah section should start with Genesis.")

listed_books <- list_xml_files(books_dir)
assert_equal_nrow(tibble(path = listed_books), 2, "Should list two book XML files.")
assert_true(all(file.exists(listed_books)), "Listed book files should exist.")

book_doc <- read_xml_document(genesis_fixture)
assert_identical_scalar(xml_name(book_doc), "Tanach", "Fixture XML root should be Tanach.")
assert_identical_scalar(get_book_name(genesis_fixture), "Genesis", "Book name should be derived from XML file name.")
assert_identical_scalar(get_book_name(genesis_dh_fixture, "\\.DH\\.xml$"), "Genesis", "DH book name should strip DH suffix.")

verse_one <- xml_find_first(book_doc, "//v[@n='1']")
token_nodes <- extract_token_nodes(verse_one)
first_token <- token_nodes[[1]]

assert_identical_scalar(length(token_nodes), 2L, "Verse one should expose two token nodes.")
assert_identical_scalar(extract_word_text(first_token), "בְּרֵאשִׁ֖ית", "Word text should exclude inline note markers.")
assert_identical_scalar(extract_note_codes(first_token)[[1]], "t", "First token should retain t note code.")
assert_identical_scalar(extract_node_number(verse_one), 1L, "Verse number should parse from n attribute.")
assert_equal_nrow(empty_inline_note_rows(), 0, "Empty inline note rows helper should return zero-row tibble.")

note_lookup <- parse_note_lookup(book_doc)
assert_identical_scalar(unname(note_lookup["t"]), "Transcription uncertain.", "Note lookup should map t code.")

note_entry <- build_note_entry(first_token, 1L, note_lookup)
assert_identical_scalar(note_entry[[1]], "token_1:w:בְּרֵאשִׁ֖ית[t] Transcription uncertain.", "Note entry should describe token note.")

inline_note_text <- extract_inline_notes(verse_one, note_lookup)
assert_true(str_detect(inline_note_text, "token_1:w:בְּרֵאשִׁ֖ית\\[t\\]"), "Verse inline note text should include the t marker.")

note_rows <- build_inline_note_rows("Genesis", 1L, 1L, first_token, 1L, note_lookup)
assert_equal_nrow(note_rows, 1, "Token with one note code should yield one note row.")
assert_identical_scalar(note_rows$Note_Code[[1]], "t", "Note row should keep the t code.")

verse_text <- parse_verse_text(verse_one)
assert_identical_scalar(verse_text, "בְּרֵאשִׁ֖ית בָּרָ֣א", "Verse text should join cleaned word text.")

verse_record <- parse_verse_record("Genesis", 1L, verse_one, note_lookup)
assert_identical_scalar(verse_record$Verse[[1]], 1L, "Verse record should include verse number.")
assert_identical_scalar(verse_record$Text[[1]], "בְּרֵאשִׁ֖ית בָּרָ֣א", "Verse record should include cleaned text.")

verse_two <- xml_find_first(book_doc, "//v[@n='2']")
verse_inline_notes <- parse_verse_inline_notes("Genesis", 1L, verse_two, note_lookup)
assert_equal_nrow(verse_inline_notes, 1, "Verse two should yield one normalized inline note row.")
assert_identical_scalar(verse_inline_notes$Token_Type[[1]], "q", "Verse two note should come from q token.")

chapter_node <- xml_find_first(book_doc, "//c[@n='1']")
chapter_records <- parse_book_chapter_records("Genesis", chapter_node, note_lookup)
chapter_inline_notes <- parse_book_chapter_inline_notes("Genesis", chapter_node, note_lookup)
assert_equal_nrow(chapter_records, 2, "Chapter records should include both verses.")
assert_equal_nrow(chapter_inline_notes, 2, "Chapter inline notes should include both marked tokens.")

book_records <- parse_book_xml(genesis_fixture)
book_inline_notes <- parse_book_inline_notes(genesis_fixture)
assert_equal_nrow(book_records, 2, "Book parser should emit one row per verse.")
assert_equal_nrow(book_inline_notes, 2, "Inline notes parser should emit one row per note.")
assert_true(!str_detect(book_records$Text[[1]], "[A-Za-z]"), "Parsed book text should not contain Latin note codes.")

dh_doc <- read_xml_document(genesis_dh_fixture)
dh_chapter <- xml_find_first(dh_doc, "//c[@n='1']")
dh_verse <- xml_find_first(dh_doc, "//v[@n='1']")
parsed_dh_verse <- parse_dh_verse(dh_verse, 1L)
parsed_dh_chapter <- parse_dh_chapter(dh_chapter)
parsed_dh_book <- parse_dh_xml(genesis_dh_fixture)
named_dh <- parse_named_dh_xml(genesis_dh_fixture)

assert_identical_scalar(parsed_dh_verse$DH_Source[[1]], "P", "DH verse parser should keep the source code.")
assert_equal_nrow(parsed_dh_chapter, 2, "DH chapter parser should return both verses.")
assert_equal_nrow(parsed_dh_book, 2, "DH book parser should return both verses.")
assert_identical_scalar(named_dh$Book[[1]], "Genesis", "Named DH parser should append book name.")

appended <- append_book_name(parsed_dh_book, "Genesis")
assert_true(all(appended$Book == "Genesis"), "append_book_name should populate the book column.")

unordered <- tibble(Book = c("Exodus", "Genesis"), Chapter = c(1L, 1L), Verse = c(1L, 2L))
ordered <- order_by_canonical(unordered, canonical_order)
assert_identical_scalar(as.character(ordered$Book[[1]]), "Genesis", "Canonical ordering should move Genesis before Exodus.")

joined <- join_dh_sources(book_records, named_dh)
assert_identical_scalar(joined$DH_Source[[1]], "P", "DH sources should join onto verse records.")

all_books <- parse_all_books(books_dir)
all_notes <- parse_all_inline_notes(books_dir)
all_dh <- parse_all_dh(dh_dir)
assert_equal_nrow(all_books, 3, "All books parser should combine both fixture books.")
assert_equal_nrow(all_notes, 2, "All inline notes parser should combine note rows.")
assert_equal_nrow(all_dh, 2, "All DH parser should combine DH rows.")

assert_identical_scalar(assign_section("Genesis", book_sections), "Torah", "Genesis should map to Torah section.")
assert_true(is.na(assign_section("Unknown", book_sections)), "Unknown books should return missing section.")

sectioned <- add_section_label(joined, book_sections)
assert_identical_scalar(sectioned$section[[1]], "Torah", "Section labeling should add Torah for Genesis.")

assert_identical_scalar(normalize_text("וֽ͏ַיְהִי"), stringi::stri_trans_nfc("וֽ͏ַיְהִי"), "normalize_text should NFC-normalize strings.")
assert_identical_scalar(strip_hebrew_marks("בְּרֵאשִׁ֖ית"), "בראשית", "strip_hebrew_marks should remove cantillation and vowel marks.")

marked_df <- tibble(
  Book = "Genesis",
  Chapter = 1L,
  Verse = 1L,
  Text = "בְּרֵאשִׁ֖ית",
  Inline_Notes = NA_character_,
  DH_Source = "P"
)
cleaned_df <- remove_markings(marked_df)
assert_identical_scalar(cleaned_df$text_without_marks[[1]], "בראשית", "remove_markings should add text_without_marks.")

selected_df <- select_tanach_columns(sectioned %>% remove_markings())
assert_identical_scalar(
  paste(names(selected_df), collapse = ","),
  "section,book,chapter,verse,text,text_without_marks,inline_notes,dh_source",
  "select_tanach_columns should keep the output schema stable."
)

tanach_with_dh <- build_tanach_with_dh(books_dir, dh_dir, canonical_order)
tanach_df <- build_tanach_df(books_dir, dh_dir, canonical_order, book_sections)
project_outputs <- build_project_outputs(books_dir, dh_dir, canonical_order, book_sections)

assert_equal_nrow(tanach_with_dh, 3, "General contractor should build all verse rows before cleanup.")
assert_equal_nrow(tanach_df, 3, "Final Tanach dataframe should include all verses.")
assert_true("inline_notes" %in% names(tanach_df), "Final Tanach dataframe should retain inline_notes column.")
assert_equal_nrow(project_outputs$tanach_df, 3, "Project outputs should include cleaned Tanach dataframe.")
assert_equal_nrow(project_outputs$tanach_inline_notes, 2, "Project outputs should include normalized note table.")

tanach_output_path <- file.path(temp_root, "tidy_tanach.rds")
inline_output_path <- file.path(temp_root, "tanach_inline_notes.rds")
write_project_outputs(
  books_folder = books_dir,
  dh_folder = dh_dir,
  canonical_order = canonical_order,
  book_sections = book_sections,
  tanach_output_path = tanach_output_path,
  inline_notes_output_path = inline_output_path
)
assert_true(file.exists(tanach_output_path), "write_project_outputs should write the main Tanach RDS.")
assert_true(file.exists(inline_output_path), "write_project_outputs should write the inline notes RDS.")

real_genesis <- parse_book_xml("books/Genesis.xml")
real_inline_notes <- parse_book_inline_notes("books/Genesis.xml") %>%
  clean_names()

genesis_2_8 <- real_genesis %>%
  dplyr::filter(Book == "Genesis", Chapter == 2L, Verse == 8L)
genesis_5_29 <- real_genesis %>%
  dplyr::filter(Book == "Genesis", Chapter == 5L, Verse == 29L)
real_qere <- real_inline_notes %>%
  dplyr::filter(book == "Genesis", chapter == 24L, verse == 33L, token_type == "q", note_code == "q")

assert_true(!str_detect(genesis_2_8$Text[[1]], "[A-Za-z]"), "Real Genesis 2:8 text should not contain Latin note codes.")
assert_true(str_detect(genesis_2_8$Inline_Notes[[1]], "token_5:w:בְּעֵ֖דֶן\\[t\\]"), "Real Genesis 2:8 should preserve the t note.")
assert_true(!str_detect(genesis_5_29$Text[[1]], "[A-Za-z]"), "Real Genesis 5:29 text should not contain Latin note codes.")
assert_true(str_detect(genesis_5_29$Inline_Notes[[1]], "token_6:w:זֶ֞֠ה\\[c\\]"), "Real Genesis 5:29 should preserve the c note.")
assert_equal_nrow(real_qere, 1, "Real Genesis 24:33 should retain the qere note row.")

unlink(temp_root, recursive = TRUE, force = TRUE)

cat("All make_data_frame tests passed.\n")
