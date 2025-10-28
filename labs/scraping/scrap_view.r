library(tidyr)
library(dplyr)

df <- read.csv2("result.csv")
tags <- df$tags
tagsLabels <- factor(tags)
# df$tags <- as.numeric(tagsLabels)
# head(levels(tagsLabels))
# View(df)

# plot(df$upvotes, df$comments,
#     col = "red", type = "p", pch = 16,
#     xlab = "Length", ylab = "ShellDiameter", main = "Зависимость диаметра раковины от длины особи"
# )

# model <- lm(formula = df$upvotes ~ df$comments, df)


# abline(model, col = "blue", lwd = "3")

# confint <- predict(model,
#     newdata = data.frame(Length = 2.5),
#     interval = "confidence"
# )

library(stringr)

tagsList <- str_split(df$tags, " ")

dfExpanded <- data.frame(
    id = rep(seq_len((nrow(df))), sapply(tagsList, length)),
    tags = unlist(tagsList),
    stringsAsFactors = FALSE
)

notListColumns <- df[, !names(df) %in% "tags", drop = FALSE]
df <- cbind(
    notListColumns[rep(seq_len(nrow(notListColumns)), sapply(tagsList, length)), , drop = FALSE],
    tags = unlist(tagsList)
)
tagFrequency <- df %>%
    count(tags, sort = TRUE)

top25tags <- tagFrequency[1:25, ]

df <- df %>%
    mutate(
        tag_index = match(tags, top25tags[1, ]),
        tag_index = ifelse(is.na(tag_index), 0, 1)
    )

df$names <- tolower(df$names)
View(df)
