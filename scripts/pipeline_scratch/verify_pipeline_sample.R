
# Verifying outputs of pipeline_scratch.R

load("../../Toolkit_v2.1.RData")
source("../lib/pipeline_functions.R")
source("pipeline_scratch.R")

# Comparison function
compare_objects <- function(generated, reference, label) {
  cat("Checking:", label, "\n")
  result <- all.equal(
    generated,
    reference,
    check.attributes = FALSE,
    tolerance = 0
  )
  if(isTRUE(result)) {
    cat("PASS: Objects match exactly\n")
    return(TRUE)
  } else{
    cat("FAIL: Objects don't match exactly\n")
    print(result)
    return(FALSE)
  }
}

# extracts corresponding sample rows from reference mappings
subset_reference <- function(reference, rows) {
  result <- reference
  # 1st element: list of word mappings
  result[[1]] <- reference[[1]][rows]
  # 2nd element: matrix
  result[[2]] <- reference[[2]][rows, , drop = FALSE]
  return(result)
}

ref_words_PG <- subset_reference(all_words_PG, rows)
ref_words_ONC <- subset_reference(all_words_ONC, rows)
ref_words_OC <- subset_reference(all_words_OC, rows)
ref_words_OR <- subset_reference(all_words_OR, rows)

#comparisons
results <- list()
results$words <- list(
  PG = compare_objects(my_words_PG, ref_words_PG, "Words: PG"),
  ONC = compare_objects(my_words_ONC, ref_words_ONC, "Words: ONC"),
  OC = compare_objects(my_words_OC, ref_words_OC, "Words: OC"),
  OR = compare_objects(my_words_OR, ref_words_OR, "Words: OR")
)

# reference sample statistical tables
ref_tables_PG <- make_tables(ref_words_PG)
ref_tables_ONC <- make_tables(ref_words_ONC)
ref_tables_OC <- make_tables(ref_words_OC)
ref_tables_OR <- make_tables(ref_words_OR)

# frequency-weighted tables
ref_tables_PG_freq <- make_tables(ref_words_PG, weight = corpus$freq)
ref_tables_ONC_freq <- make_tables(ref_words_ONC, weight = corpus$freq)
ref_tables_OC_freq <- make_tables(ref_words_OC, weight = corpus$freq)
ref_tables_OR_freq <- make_tables(ref_words_OR, weight = corpus$freq)


# compare statistical tables
results$tables <- list(
  PG = compare_objects(my_tables_PG, ref_tables_PG, "Tables: PG"),
  PG_freq = compare_objects(my_tables_PG_freq, ref_tables_PG_freq, "Tables: PG frequency"),

  ONC = compare_objects(my_tables_ONC, ref_tables_ONC, "Tables: ONC"),
  ONC_freq = compare_objects(my_tables_ONC_freq, ref_tables_ONC_freq, "Tables: ONC frequency"),

  OC = compare_objects(my_tables_OC, ref_tables_OC, "Tables: OC"),
  OC_freq = compare_objects(my_tables_OC_freq, ref_tables_OC_freq, "Tables: OC frequency"),

  OR = compare_objects(my_tables_OR, ref_tables_OR, "Tables: OR"),
  OR_freq = compare_objects(my_tables_OR_freq, ref_tables_OR_freq, "Tables: OR frequency")
)
ref_parsed <- parse_corpus(corpus, ref_words_PG)
sp <- corpus$spelling
pr <- corpus$pronunciation

ref_scored_PG <- map_value(sp, pr, "PG", ref_tables_PG, parsed_corpus = ref_parsed)
ref_scored_ONC <- map_value(sp, pr, "ONC", ref_tables_ONC)
ref_scored_OC <- map_value(sp, pr, "OC", ref_tables_OC)
ref_scored_OR <- map_value(sp, pr, "OR", ref_tables_OR)

# compare scored words
results$scored <- list(
  PG = compare_objects(my_scored_PG, ref_scored_PG, "Scored: PG"),
  ONC = compare_objects(my_scored_ONC, ref_scored_ONC, "Scored: ONC"),
  OC = compare_objects(my_scored_OC, ref_scored_OC, "Scored: OC"),
  OR = compare_objects(my_scored_OR, ref_scored_OR, "Scored: OR")
)


# compare parsing outputs
results$parsed <- list()
for (i in seq_along(my_parsed)) {
  results$parsed[[paste0("output_", i)]] <- compare_objects(
    my_parsed[[i]],
    ref_parsed[[i]],
    paste("Parsing output", i)
  )
}

print(unlist(results))
cat("\nAll comparisons passed:",
    all(unlist(results)), "\n")
