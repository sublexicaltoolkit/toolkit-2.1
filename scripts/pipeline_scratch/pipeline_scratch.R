# Stage 0
toolkit_ref <- new.env()
load("../../Toolkit_v2.1.RData", envir = toolkit_ref)

for (nm in ls(toolkit_ref, all.names = TRUE)) {
  obj <- get(nm, envir = toolkit_ref)
  if (is.function(obj)) assign(nm, obj, envir = globalenv())
}

grains  <- c("PG", "ONC", "OC", "OR")
weights <- c("default")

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
my_words_PG  <- map_PG(corpus$spelling, corpus$pronunciation)
my_words_ONC <- map_ONC(corpus$spelling, corpus$pronunciation)
my_words_OC  <- map_OC(corpus$spelling, corpus$pronunciation)
my_words_OR  <- map_OR(corpus$spelling, corpus$pronunciation)

# Stage 4

# Default tables
my_tables_PG  <- make_tables(my_words_PG)
my_tables_ONC <- make_tables(my_words_ONC)
my_tables_OC  <- make_tables(my_words_OC)
my_tables_OR  <- make_tables(my_words_OR)

# Frequency-weighted tables
my_tables_PG_freq  <- make_tables(my_words_PG, weight = corpus$freq)
my_tables_ONC_freq <- make_tables(my_words_ONC, weight = corpus$freq)
my_tables_OC_freq  <- make_tables(my_words_OC, weight = corpus$freq)
my_tables_OR_freq  <- make_tables(my_words_OR, weight = corpus$freq)

# Stage 5
my_parsed <- parse_corpus(corpus, my_words_PG)

# Stage 6

sp <- corpus$spelling
pr <- corpus$pronunciation

scored <- list(
  PG = list(
    default = map_value(sp, pr, "PG", my_tables_PG,
                        parsed_corpus = my_parsed)
  ),
  ONC = list(
    default = map_value(sp, pr, "ONC", my_tables_ONC)
  ),
  OC = list(
    default = map_value(sp, pr, "OC", my_tables_OC)
  ),
  OR = list(
    default = map_value(sp, pr, "OR", my_tables_OR)
  )
)

# for verifier
my_scored_PG  <- scored$PG$default
my_scored_ONC <- scored$ONC$default
my_scored_OC  <- scored$OC$default
my_scored_OR  <- scored$OR$default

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

corpus_pp <- my_parsed[[4]]
for (col in c("pp_mean", "pp_min", "pp_freq_mean", "pp_freq_min")) {
  my_measures[[col]] <- corpus_pp[[col]][match(my_measures$spelling, corpus_pp$spelling)]
}

write.csv(my_measures, "full_pipeline_measures.csv", row.names = FALSE)
