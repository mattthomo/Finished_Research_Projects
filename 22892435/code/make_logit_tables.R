# this function creates the tables for my logit regressions

# make_logit_tables1 <- function(model1, model2){
#
#
# library(broom)
# library(dplyr)
# library(knitr)
# library(kableExtra)
#
# # Tidy both
# tidy1 <- tidy(model1, conf.int = F)
#
# tidy2 <- tidy(model2, conf.int = F)
#
# # Combine, compute OR & stars
# logit_results <- bind_rows(tidy1, tidy2) %>%
#     filter(term != "(Intercept)") %>%
#     mutate(
#         odds_ratio = exp(estimate),
#         stars = case_when(
#             p.value < 0.001 ~ "***",
#             p.value < 0.01  ~ "**",
#             p.value < 0.05  ~ "*",
#             TRUE ~ ""
#         ),
#         odds_ratio = round(odds_ratio, 3),
#         std.error = round(std.error, 3),
#         p.value = round(p.value, 3)
#     )
#
# # Final table
# logit_results %>%
#     select(term, odds_ratio, std.error, p.value, stars) %>%
#     rename(Predictor = term,
#         `Odds Ratio` = odds_ratio,
#         `Std. Error` = std.error,
#         `p-value` = p.value,
#         `Signif.` = stars
#     ) %>%
#     kable(
#         caption = "Logistic Regression Results with top 10 words from Random Forest prediction \\label{tab1}",
#         align = "lcccc",
#         format = "latex",
#         booktabs = T
#     ) %>%
#     kable_styling(full_width = FALSE,
#                   bootstrap_options = c("striped", "hold position"),
#                   font_size = 8) %>%
#     footnote(general = "Source: Computed by author",
#              threeparttable = T,
#              footnote_as_chunk = T,
#              general_title = "",
#              escape = T) %>%
#     add_header_above(
#         c("Dependent variable: odds that the advert is from a male-dominated industry" = 5),
#         bold = TRUE
#     )
#
#
#
# }


make_logit_tables <- function(model1, model2){

    library(broom)
    library(dplyr)
    library(knitr)
    library(kableExtra)

    # 1️⃣ Tidy both models
    tidy1 <- tidy(model1, conf.int = FALSE) %>%
        mutate(model = "Top 5 Words")
    tidy2 <- tidy(model2, conf.int = FALSE) %>%
        mutate(model = "Bottom 5 Words")

    # 2️⃣ Combine, calculate OR, SE, stars
    logit_results <- bind_rows(tidy1, tidy2) %>%
        filter(term != "(Intercept)") %>%
        mutate(
            odds_ratio = round(exp(estimate), 3),
            se = round(std.error, 3),
            stars = case_when(
                p.value < 0.001 ~ "***",
                p.value < 0.01 ~ "**",
                p.value < 0.05 ~ "*",
                TRUE ~ ""
            ),
            se_with_stars = paste0(se, stars)
        )

    # 3️⃣ Make table with 2 rows per predictor (OR row, then SE row)
    results_table <- logit_results %>%
        select(term, odds_ratio, se_with_stars) %>%
        rename(
            Predictor = term,
            `Odds Ratio` = odds_ratio
        ) %>%
        mutate(row_type = "estimate") %>%
        bind_rows(
            logit_results %>%
                select(term, se_with_stars) %>%
                rename(Predictor = term) %>%
                mutate(
                    `Odds Ratio` = paste0("(", se_with_stars, ")"),
                    row_type = "se"
                )
        ) %>%
        arrange(Predictor, row_type) %>%
        select(-row_type)  # ✅ drop row_type helper column

    # ✅ Now model is gone — only Predictor and OR

    # 4️⃣ Make final LaTeX table
    results_table %>%
        kable(
            caption = "Logistic Regression Results with top 10 words from Random Forest prediction \\label{tab1}",
            format = "latex",
            booktabs = TRUE
        ) %>%
         add_header_above(
             c(" " = 1, "Dependent variable: odds that the advert is from a male-dominated industry" = ncol(results_table) - 1),
             bold = TRUE) %>%
        kable_styling(
            latex_options = c("striped", "hold_position"),
            font_size = 8
        ) %>%
        footnote(
            general = "Source: Computed by author",
            threeparttable = TRUE,
            footnote_as_chunk = TRUE,
            general_title = "",
            escape = TRUE
        )


}
