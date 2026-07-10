# function creating tokens from the careers dataframe

create_careers_tokens <- function(df){

    career_tokens <- tokens(tolower(df$ad_text),
                            remove_punct = T,
                            remove_symbols = T,
                            remove_numbers = T,
                            remove_url = T,
                            verbose = T)
    career_tokens
}
