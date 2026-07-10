# want to create function which joins all of careers data

join_careers_data <- function(df){

    join_df <- df %>%
        select(-date_added) %>%
        filter(!ad_id %in% c("NULL", "")) %>%
        left_join(careers_text, by = "ad_id") %>%
        select(date_added, ad_id, salary, sector, esco, ad_text)

    join_df
}
