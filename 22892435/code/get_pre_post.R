# this function gets the tokens pre- and post-word that we used in the `kwic` function

get_pre_post <- function(kwic_df){

    pre_post_df <- kwic_df %>%
        unite("text", c(pre, post)) %>%
        select(docname, text)

    pre_post_df
}
