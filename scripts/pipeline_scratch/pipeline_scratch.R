# Stage 0
toolkit_ref <- new.env()
load("../../Toolkit_v2.1.RData", envir = toolkit_ref)

for (nm in ls(toolkit_ref, all.names = TRUE)) {
  obj <- get(nm, envir = toolkit_ref)
  if (is.function(obj)) assign(nm, obj, envir = globalenv())
}

grains  <- c("PG", "ONC", "OC", "OR")
weights <- c("default", "noposition", "freq", "freq_noposition")

# Stage 1
wordlist <- read.csv("../../data/wordlist_v2_1.csv", fileEncoding = "UTF-8",
                     stringsAsFactors = FALSE)
read_map <- function(f) read.csv(file.path("../../data/mappings", f),
                                 fileEncoding = "UTF-8", colClasses = "character")
word_initial_mappings     <- read_map("word_initial_mappings.csv")
word_final_mappings       <- read_map("word_final_mappings.csv")
syllable_initial_mappings <- read_map("syllable_initial_mappings.csv")
syllable_medial_mappings  <- read_map("syllable_medial_mappings.csv")
syllable_final_mappings   <- read_map("syllable_final_mappings.csv")
rows <- seq(1, nrow(wordlist), by = 100)
corpus <- wordlist[rows, ]

# Stage 2
corpus$spelling <- replace_accented_vowels(corpus$spelling)

# Stage 3
all_words_PG  <- map_PG (corpus$spelling, corpus$pronunciation)
all_words_ONC <- map_ONC(corpus$spelling, corpus$pronunciation)
all_words_OC  <- map_OC (corpus$spelling, corpus$pronunciation)
all_words_OR  <- map_OR (corpus$spelling, corpus$pronunciation)


# Stage 4

all_tables_PG                 <- make_tables(all_words_PG)
all_tables_PG_noposition      <- make_tables(all_words_PG, positional = FALSE)
all_tables_PG_freq            <- make_tables(all_words_PG, weight = corpus$freq)
all_tables_PG_freq_noposition <- make_tables(all_words_PG, weight = corpus$freq, positional = FALSE)

all_tables_ONC                <- make_tables(all_words_ONC)
all_tables_ONC_noposition     <- make_tables(all_words_ONC, positional = FALSE)
all_tables_ONC_freq           <- make_tables(all_words_ONC, weight = corpus$freq)
all_tables_ONC_freq_noposition<- make_tables(all_words_ONC, weight = corpus$freq, positional = FALSE)

all_tables_OC                 <- make_tables(all_words_OC)
all_tables_OC_noposition      <- make_tables(all_words_OC, positional = FALSE)
all_tables_OC_freq            <- make_tables(all_words_OC, weight = corpus$freq)
all_tables_OC_freq_noposition <- make_tables(all_words_OC, weight = corpus$freq, positional = FALSE)

all_tables_OR                 <- make_tables(all_words_OR)
all_tables_OR_noposition      <- make_tables(all_words_OR, positional = FALSE)
all_tables_OR_freq            <- make_tables(all_words_OR, weight = corpus$freq)
all_tables_OR_freq_noposition <- make_tables(all_words_OR, weight = corpus$freq, positional = FALSE)

# Stage 5

parsed_corpus <- parse_corpus(corpus, all_words_PG)

# Stage 6
sp <- corpus$spelling
pr <- corpus$pronunciation

scored <- list(
  PG = list(
    # only the default PG set gets parsed_corpus, as in PROCESSING_SCRIPTS.R
    default         = map_value(sp, pr, "PG", tables$PG$default, parsed_corpus = parsed_corpus),
    noposition      = map_value(sp, pr, "PG", tables$PG$noposition),
    freq            = map_value(sp, pr, "PG", tables$PG$freq),
    freq_noposition = map_value(sp, pr, "PG", tables$PG$freq_noposition)
  ),
  ONC = list(
    default         = map_value(sp, pr, "ONC", tables$ONC$default),
    noposition      = map_value(sp, pr, "ONC", tables$ONC$noposition),
    freq            = map_value(sp, pr, "ONC", tables$ONC$freq),
    freq_noposition = map_value(sp, pr, "ONC", tables$ONC$freq_noposition)
  ),
  OC = list(
    default         = map_value(sp, pr, "OC", tables$OC$default),
    noposition      = map_value(sp, pr, "OC", tables$OC$noposition),
    freq            = map_value(sp, pr, "OC", tables$OC$freq),
    freq_noposition = map_value(sp, pr, "OC", tables$OC$freq_noposition)
  ),
  OR = list(
    default         = map_value(sp, pr, "OR", tables$OR$default),
    noposition      = map_value(sp, pr, "OR", tables$OR$noposition),
    freq            = map_value(sp, pr, "OR", tables$OR$freq),
    freq_noposition = map_value(sp, pr, "OR", tables$OR$freq_noposition)
  )
)

# Stage 7
measures   <- c("PG", "GP", "PG_freq", "G_freq", "P_freq")
statistics <- c("mean", "median", "max", "min", "sd")

pieces <- list()
for (g in grains) {
  for (w in weights) {
    for (m in measures) {
      s <- summarize_words(scored[[g]][[w]], m)       # one row per word
      s <- s[, statistics]
      names(s) <- paste0(g, "_", w, "_", m, ".", statistics)
      pieces[[length(pieces) + 1]] <- s
    }
  }
}

my_measures <- cbind(
  spelling      = corpus$spelling,
  pronunciation = corpus$pronunciation,
  do.call(cbind, pieces)
)

corpus_pp <- parsed_corpus[[4]]
for (col in c("pp_mean", "pp_min", "pp_freq_mean", "pp_freq_min")) {
  my_measures[[col]] <- corpus_pp[[col]][match(my_measures$spelling, corpus_pp$spelling)]
}

write.csv(my_measures, "full_pipeline_measures.csv", row.names = FALSE)


# Stage 8
# dataset check



