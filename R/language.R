# Language resources ---------------------------------------------------------

lang_names <- c(
  en = "English", pt = "Portuguese", fr = "French", es = "Spanish",
  de = "German", it = "Italian", nl = "Dutch", da = "Danish", fi = "Finnish",
  hu = "Hungarian", no = "Norwegian", ro = "Romanian", ru = "Russian",
  sv = "Swedish")

lexicon_languages <- c("en", "pt", "fr", "es", "de")

check_language <- function(language) {
  if (!is.character(language) || length(language) != 1L || is.na(language)) {
    stop("`language` must be a two-letter language code or \"auto\".",
         call. = FALSE)
  }
  language <- tolower(language)
  if (language != "auto" && !language %in% stopwords::stopwords_getlanguages(
    "stopwords-iso")) {
    stop("Unknown language code \"", language, "\". Use a two-letter code ",
         "such as \"en\", \"pt\", \"fr\", \"es\" or \"de\".", call. = FALSE)
  }
  language
}

get_stopwords <- function(language) {
  src <- if (language %in% stopwords::stopwords_getlanguages("snowball")) {
    "snowball"
  } else {
    "stopwords-iso"
  }
  w <- stopwords::stopwords(language, source = src)
  w <- stringi::stri_trans_tolower(w)
  extra <- switch(
    language,
    en = c("also", "can", "may", "will", "shall", "must", "might", "us",
           "one", "two", "three", "however", "thus", "therefore", "hence",
           "et", "al", "ie", "eg", "etc", "via", "per", "within", "upon",
           "among", "many", "much", "often", "even", "still", "yet"),
    pt = c("ser", "pode", "podem", "sobre", "cada", "ainda", "assim",
           "todos", "todas", "deve", "devem", "al", "et",
           "\u00e9", "s\u00e3o", "h\u00e1", "onde", "outros", "outras",
           "porque", "portanto", "entanto", "forma"),
    fr = c("plus", "peut", "peuvent", "comme", "tout", "tous", "toute",
           "toutes", "aussi", "ainsi", "cette", "entre", "al", "si", "tr\u00e8s",
           "leurs", "sans", "dont", "o\u00f9"),
    es = c("puede", "pueden", "ser", "cada", "as\u00ed", "si", "al", "et",
           "toda", "todas", "son", "debe", "deben", "tambi\u00e9n", "porque"),
    de = c("mehr", "wurde", "wurden", "sowie", "kann", "k\u00f6nnen",
           "immer", "bzw", "al", "et"),
    character())
  unique(c(w, extra, gsub("'", "", w, fixed = TRUE)))
}

detect_language <- function(text) {
  tx <- paste(utils::head(text, 400), collapse = " ")
  tx <- substr(tx, 1, 50000)
  # Some languages can be told apart by their script alone.
  letters_in <- function(script) {
    stringi::stri_count_regex(tx, paste0("\\p{", script, "}"))
  }
  total <- max(1, letters_in("L"))
  if (letters_in("Hiragana") + letters_in("Katakana") > 0.1 * total) {
    return("ja")
  }
  by_script <- c(Han = "zh", Hangul = "ko", Arabic = "ar", Greek = "el",
                 Hebrew = "he", Thai = "th", Devanagari = "hi")
  for (s in names(by_script)) {
    if (letters_in(s) > 0.5 * total) return(by_script[[s]])
  }
  w <- stringi::stri_trans_tolower(
    stringi::stri_extract_all_words(tx, omit_no_match = TRUE)[[1]])
  if (length(w) < 5) return("en")
  if (length(w) > 3000) w <- w[seq_len(3000)]
  score <- vapply(names(lang_names), function(l) {
    mean(w %in% stopwords::stopwords(l, source = "snowball"))
  }, numeric(1))
  if (max(score) < 0.05) return("en")
  names(lang_names)[which.max(score)]
}

resolve_language <- function(corpus, language) {
  language <- check_language(language)
  if (language != "auto") return(language)
  detect_language(corpus$blocks$text)
}

#' Built-in sentiment lexicon
#'
#' Returns the word list that [doc_sentiment()] uses by default. The lists
#' were written for this package and are deliberately compact: they cover
#' common evaluative words, not specialist vocabulary. You can extend the
#' result and pass it back to [doc_sentiment()] through `lexicon`.
#'
#' @param language One of `"en"`, `"pt"`, `"fr"`, `"es"` or `"de"`.
#'
#' @return A data frame with the columns `word` and `value`, where positive
#'   values mark favourable words and negative values unfavourable ones.
#' @export
#' @examples
#' head(doc_lexicon("en"))
#' table(sign(doc_lexicon("pt")$value))
doc_lexicon <- function(language = "en") {
  language <- match.arg(language, lexicon_languages)
  f <- system.file("lexicon", paste0(language, ".csv"), package = "docuViz",
                   mustWork = TRUE)
  utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
}

# Regular expressions for section names, by role, across languages.
rx_references <- paste0(
  "^(\\d+(\\.\\d+)*[.)]?\\s+)?(references|bibliography|works cited|literature cited|",
  "refer\u00eancias( bibliogr\u00e1ficas)?|bibliografia|",
  "r\u00e9f\u00e9rences( bibliographiques)?|bibliographie|",
  "referencias( bibliogr\u00e1ficas)?|bibliograf\u00eda|",
  "literatur(verzeichnis)?|quellen(verzeichnis)?)\\s*:?$")

rx_known_heading <- paste0(
  "^(abstract|summary|executive summary|introduction|background|",
  "literature review|related work|theory|methods?|methodology|",
  "materials and methods|data|results|findings|discussion|",
  "results and discussion|conclusions?|limitations|recommendations|",
  "acknowledge?ments?|references|bibliography|appendix( [a-z])?|contents|",
  "resumo|introdu\u00e7\u00e3o|m\u00e9todos?|metodologia|resultados|",
  "discuss\u00e3o|conclus\u00e3o|conclus\u00f5es|refer\u00eancias|",
  "r\u00e9sum\u00e9|m\u00e9thodes?|m\u00e9thodologie|r\u00e9sultats|",
  "r\u00e9f\u00e9rences|resumen|introducci\u00f3n|m\u00e9todo|",
  "metodolog\u00eda|discusi\u00f3n|conclusi\u00f3n|conclusiones|",
  "referencias|zusammenfassung|einleitung|einf\u00fchrung|methoden|methodik|",
  "ergebnisse|diskussion|fazit|literatur(verzeichnis)?)\\s*:?$")

# Cue phrases used by doc_summary() to find sentences with a given role.
cue_phrases <- list(
  questions = paste0(
    "\\?\\s*$|\\b(research questions?|we ask|aims? (of|to|is)|objectives?|",
    "purpose of|we (investigate|examine|explore|study)|this (study|paper|",
    "article|report) (investigates|examines|explores|asks|studies|aims)|",
    "objetivos?|pergunta de pesquisa|este (estudo|artigo) (investiga|analisa|",
    "examina)|objectifs?|cette \u00e9tude|question de recherche|",
    "pregunta de investigaci\u00f3n|este estudio|forschungsfragen?|",
    "ziel (der|dieser))\\b"),
  findings = paste0(
    "\\b(we (find|found|show|showed|observed|conclude)|results? (show|",
    "showed|suggest|suggested|indicate|indicated|reveal|revealed)|",
    "findings? (show|suggest|indicate)|significant(ly)?|",
    "(evidence|analysis) (shows?|suggests?|indicates?)|in conclusion|",
    "resultados? (mostram|indicam|sugerem|muestran|indican|sugieren)|",
    "conclu(\u00edmos|imos|ye|yen)|les r\u00e9sultats|nous (montrons|",
    "constatons|concluons)|(die )?ergebnisse (zeigen|deuten))\\b"),
  methods = paste0(
    "\\b(we (used|use|collected|surveyed|interviewed|estimated|analy[sz]ed|",
    "fitted)|sample of|participants?|questionnaires?|regression|",
    "data (were|was) (collected|analy[sz]ed)|random(ly|ised|ized)|",
    "amostra|question\u00e1rios?|regress\u00e3o|\u00e9chantillon|",
    "muestra|encuesta|stichprobe|frageb(o|\u00f6)gen)\\b"))
