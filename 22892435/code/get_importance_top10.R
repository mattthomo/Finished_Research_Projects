# this function gets the top 10 words from the random forest

get_importance_top10 <- function(model){

    # Get importance table
    importance_df <- as.data.frame(importance(model)) %>%
        rownames_to_column("word") %>%
        arrange(desc(MeanDecreaseAccuracy))

    top10 <- importance_df$word[1:10]

    top10
}
