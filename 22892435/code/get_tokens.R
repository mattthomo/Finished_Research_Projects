# this function tokenises text. Requires a `pre-post` dataframe. Also cleans up underscores and other artefacts

get_tokens <- function(pre_post_df, n){

    library(tidytext)

    tokens_df <- pre_post_df %>%
        unnest_tokens(input = text,
                      output = word,
                      token = "ngrams",
                      n = n) # specify nr of words you want to split tokens into here

    tokens_df <- tokens_df %>%
        mutate(word = gsub("_", "\\1", word)) %>%
        anti_join(stop_words, by = join_by(word))

    tokens_df
}
