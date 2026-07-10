# this function visualises the Wilcox table results in the Paper markdown

visualise_wilcox_table <- function(df, title){

    wilcox_table <- df %>%
        kable(
            format = "latex",
            booktabs = TRUE,
            caption = title,
            col.names = c("Test Component", "Result"),
            align = c("l", "l")
        ) %>%
        kable_styling(
            latex_options = c("hold_position", "striped"),
            full_width = FALSE,
            font_size = 10
        ) %>%
        column_spec(1, width = "3cm") %>%
        column_spec(2, width = "6cm")

    wilcox_table
}