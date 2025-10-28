library(rvest)
library(stringr)
resultList <- list()

for (page in seq(1000, step = 1))
{
    tryCatch(
        {
            path <- paste(c("https://lobste.rs/active/page/", as.character(page)), collapse = "")

            req <- read_html(path)
            list <- req |> html_elements("li")
            upvotes <- list |>
                html_elements(".upvoter") |>
                html_text() |>
                as.numeric()

            names <- list |>
                html_elements(".u-url") |>
                html_text()

            comments <- list |>
                html_elements(".comments_label") |>
                html_elements("a") |>
                html_text2() |>
                as.vector()
            comments <- str_extract(comments, "\\d+")
            comments <- as.numeric(comments)
            comments[is.na(comments)] <- 0

            time <- list |>
                html_elements("time") |>
                html_attr("datetime") |>
                as.POSIXct(format = "%Y-%m-%d %H:%M:%S%z")

            tags <- list |>
                html_elements(".tags") |>
                as.vector() |>
                html_text2()

            df <- data.frame(
                upvotes = upvotes,
                names = names,
                comments = comments,
                time = time,
                tags = tags
            )

            resultList[[page]] <- df
        },
        error = function(e) {

        }
    )
}
dfFinal <- do.call(rbind, resultList)
write.table(dfFinal, "result123.csv", sep = ";", row.names = FALSE, append = TRUE, col.names = FALSE)
