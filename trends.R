d <- read.csv("trends_blush_monthly.csv", check.names = FALSE)
d$Time <- as.Date(d$Time)
d <- d[d$Time < as.Date("2026-12-01"), ]
matplot(d$Time, d[, 2:3], type = "l", lty = 1, col = c("red", "blue"),
        xaxt = "n", xlab = "", ylab = "Search interest")
axis.Date(1, at = seq(as.Date("2022-01-01"), max(d$Time), by = "year"), format = "%Y")
legend("topleft", names(d)[2:3], col = c("red", "blue"), lty = 1)
aggregate(d[, 2:3], by = list(year = format(d$Time, "%Y")), FUN = mean)
colMeans(d[d$Time >= as.Date("2024-06-01"), 2:3])
s <- read.csv("trends_blush_state.csv", check.names = FALSE)
top <- head(s[order(-s[["rhode blush"]]), ], 10)
par(mar = c(9, 4, 2, 1))
barplot(top[["rhode blush"]], names.arg = top$Region, las = 2,
        ylab = "Rhode share (%)")
r <- read.csv("review_tally.csv")
aggregate(rating ~ product, r, mean)
table(r$product, r$recommend)
par(mar = c(6, 4, 4, 2), mfrow = c(1, 2))
for (v in c(1, -1)) {
  m <- sapply(r[c("pigment", "blend", "longevity", "shade")],
              function(x) tapply(x %in% v, r$product, sum))
  barplot(m, beside = TRUE, col = c("red", "blue"), ylim = c(0, 20), las = 2,
          main = if (v == 1) "Positive" else "Negative",
          args.legend = list(x = "topleft"),
          legend.text = if (v == 1) rownames(m))
}
par(mfrow = c(1, 1))