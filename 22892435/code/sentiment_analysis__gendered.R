# this function performs a sentiment analysis on the dataframe of gendered ads.
# we want to ask here if there are more negative or positive words associated with each gender of ad

sentiment_analysis_gendered <- function(gendered_df){

    library(tidytext) # need for `get_sentiments`

    senti_analysis_df <- gendered_df %>%
        left_join(careers_main %>%
                      select(ad_text, ad_id), by = "ad_id") %>%
        unnest_tokens(word, ad_text) %>%
        anti_join(stop_words, by = "word") %>%
        # want to use sentiments from "bing" dictionary
        left_join(get_sentiments("bing"), by = "word") %>%
        drop_na() %>%
        count(ad_id, ad_gender, sentiment, name = "obs") %>%
        pivot_wider(names_from = "sentiment", values_from = "obs",
                    values_fill = 0) %>%
        mutate(sentiment = (positive - negative)/(positive + negative))

    senti_analysis_df
}
