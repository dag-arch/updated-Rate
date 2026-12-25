library(httr2)
library(ggplot2)

res <- request("https://allratestoday.com/api/v1/central-bank/nbe/latest") |>
  req_url_query(source = "USD", target = "ETB") |>
  req_auth_bearer_token(Sys.getenv("RATES_KEY")) |>
  req_perform() |>
  resp_body_json()

new <- data.frame(Date = as.Date(res$rate_date), ETB_per_USD = res$rate)

file <- "etb_usd.csv"
if (file.exists(file)) {
  old <- read.csv(file)
  old$Date <- as.Date(old$Date)
  new <- rbind(old, new)
}
new <- new[!duplicated(new$Date), ]
write.csv(new, file, row.names = FALSE)

p <- ggplot(new, aes(Date, ETB_per_USD)) +
  geom_line(colour = "blue", linewidth = 1) +
  geom_point(colour = "blue") +
  labs(title = "Official ETB/USD Rate Over Time",
       y = "Exchange Rate (ETB per 1 USD)") +
  theme_minimal()

ggsave("etb_usd.png", p, width = 7, height = 5, bg = "white")
