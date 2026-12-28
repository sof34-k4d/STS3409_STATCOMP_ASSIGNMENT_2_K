source("person1_anova.R")
daily <- ga2_prepare_data("data/hanoi_climate_daily.csv")
wind <- ga2_run_test(daily, "wind_speed", "decade")
events <- read.csv("results/Hanoi_Outlier_Event_Cross_Reference.csv", fileEncoding = "UTF-8-BOM")
blue <- "#176477"
orange <- "#AD5426"
ink <- "#213849"
pale <- "#DCE8ED"

png("figures/wind_by_decade.png", width = 1350, height = 620,
    res = 145, pointsize = 16, bg = "white")
par(mar = c(3.2, 4.6, 0.8, 0.65), mgp = c(2.8, .58, 0), tcl = -.22,
    las = 1, col.axis = ink, col.lab = ink, bty = "n")
d <- wind$annual_values
groups <- factor(d$group, levels = wind$groups$group)
plot(NA, xlim = c(.45, 6.55), ylim = c(2.2, 3.02), xaxt = "n",
     xlab = "", ylab = "Annual mean wind speed (m/s)")
abline(h = seq(2.2, 3, by = .2), col = pale)
axis(1, seq_len(6), labels = levels(groups), tick = FALSE)
boxplot(d$mean ~ groups, add = TRUE, axes = FALSE, boxwex = .52,
        border = blue, col = "#E5F0F3", outline = FALSE)
offset <- rep(seq(-.18, .18, length.out = 10), 6)
points(as.integer(groups) + offset, d$mean, pch = 16, cex = .66, col = blue)
points(seq_len(6), wind$groups$mean, pch = 18, cex = 1.6, col = orange)
legend("topright", c("Annual means", "Decade means"), pch = c(16, 18),
       col = c(blue, orange), bty = "n", cex = .78, inset = .015)
dev.off()

event_dates <- c("1977-07-21", "2013-08-03", "2008-08-07")
selected <- events[match(event_dates, events$date), ]
stopifnot(nrow(events) == 100L, all(selected$date == event_dates),
          all(selected$track_screen == "Same UTC date"))
selected <- selected[3:1, ]
labels <- paste0(selected$documented_event, "\n", format(as.Date(selected$date), "%d %b %Y"))
png("figures/event_rainfall.png", width = 1220, height = 590,
    res = 150, pointsize = 16, bg = "white")
par(mar = c(3.45, 8.7, 0.6, 0.8), mgp = c(2.4, 0.6, 0),
    las = 1, tcl = -0.2, col.axis = ink, col.lab = ink, bty = "n")
at <- barplot(selected$precipitation, horiz = TRUE, col = c(blue, blue, orange),
              border = NA, xlim = c(0, 155), names.arg = labels,
              xlab = "Daily GLDAS precipitation (mm/day)", cex.names = .9)
text(selected$precipitation + 3, at, labels = sprintf("%.2f", selected$precipitation),
     adj = 0, cex = .88, col = ink)
dev.off()

