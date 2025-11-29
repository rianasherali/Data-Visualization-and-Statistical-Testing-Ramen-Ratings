ramen <- read.csv("ramen-ratings.csv")
head(ramen)

#clean data- remove unrated/blank stars, stars --> numeric, remove rows w NA stars
ramen_clean <- ramen[ramen$Stars != "Unrated" & ramen$Stars != "",]
ramen_clean$Stars <- as.numeric(ramen_clean$Stars)
ramen_clean <- ramen_clean[!is.na(ramen_clean$Stars),]
ramen_clean$RatingGroup <- cut(ramen_clean$Stars,
                               breaks = c(0, 1, 2, 3, 4, 5),
                               labels = c("1", "2", "3", "4", "5"),
                               include.lowest = TRUE)
#STYLE X STARS
table <- table(ramen_clean$Style, ramen_clean$RatingGroup)
mosaicplot(table,
           main = "Ramen Style vs. Star Rating",
           xlab = "Ramen Style",
           ylab = "Star Rating",
           col = c("lightcoral", "moccasin", "lightyellow", "lightgreen", "mediumaquamarine"),
           border = "black")

#COUNTRY X STARS
boxplot(ramen_clean$RatingGroup ~ ramen_clean$Country, data = ramen_clean,
        main = "Star Rating by Country",
        ylab = "Star Rating",
        xlab = "",
        col = "mistyrose",
        las = 2)

#BRAND X STARS (top10brands to make graph more clean)
brand_counts <- sort(table(ramen_clean$Brand), decreasing = TRUE)
top_brands <- names(brand_counts)[1:10]
ramen_top <- subset(ramen_clean, Brand %in% top_brands)
boxplot(Stars ~ Brand, data = ramen_top,
        main = "Star Ratings by Brand (Top 10)",
        xlab = "Brand", ylab = "Star Ratings (1-5)",
        col = "plum",
        las = 2)


#checking statistics/numbers for various patterns
table <- table(ramen_clean$Brand, ramen_clean$Stars)
table

tapply(ramen_clean$Stars, ramen_clean$Brand, mean)
tapply(ramen_clean$Stars, ramen_clean$Style, mean)
tapply(ramen_clean$Stars, ramen_clean$Country, mean)

sum(ramen_clean$Style == "Cup")
sum(ramen_clean$Style == "Tray")
sum(ramen_clean$Style == "Pack")
sum(ramen_clean$Style == "Bowl")
