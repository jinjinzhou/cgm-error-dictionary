#!/usr/bin/env Rscript
# Supplementary Figure S2: a conflict between the two clocks, drawn with INVENTED
# readings (no patient data).
#
# The invented person wears a Dexcom-style device for 30 hours. Both clocks agree
# until system time Day 1 18:00, when the display clock is set back by 3 hours
# (for example after travel across time zones). From then on, readings in the
# display-time bins of Day 1 15:00 to 18:00 come from two different system-time
# bins. The rule of the VHA pipeline (DUP-002, conflicts within 24 hours) removes
# every reading involved; the figure applies that rule to the invented readings.
#
# Usage: Rscript analysis/scripts/draw_figure_s2_clock_conflict_example.R [OUT_DIR]   (default: results/figures)
suppressMessages({library(data.table); library(ggplot2)})
arguments <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(arguments) >= 1L) arguments[[1]] else file.path("results", "figures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
set.seed(20260927)

# an invented glucose trace, one reading every 5 minutes, system time in hours from Day 1 00:00
# Times are kept in whole minutes so that the five-minute bins are exact
# (bins computed from fractional hours misplace some readings).
system_min <- seq(6 * 60, 36 * 60, by = 5)
system_h <- system_min / 60
meal <- function(h, at, height, width = 1.1) height * pmax(0, (h - at) / width) * exp(1 - pmax(0, (h - at) / width)) * (h >= at)
glucose <- 115 + 18 * sin(2 * pi * (system_h - 4) / 24) +
  meal(system_h, 7.5, 95) + meal(system_h, 12.5, 70) + meal(system_h, 18.5, 110) + meal(system_h, 31.5, 90) +
  as.numeric(stats::filter(rnorm(length(system_h), 0, 2.2), rep(1 / 3, 3), circular = TRUE))
d <- data.table(system_min, system_h, glucose = round(glucose))
shift_at <- 18; shift_by <- 3
d[, display_min := system_min - fifelse(system_h >= shift_at, shift_by * 60, 0)]
d[, display_h := display_min / 60]

# the rule: within a display-time bin, readings from more than one system-time bin (within 24 hours) are all removed
d[, `:=`(display_bin = display_min %/% 5, system_bin = system_min %/% 5)]
d[, conflict := uniqueN(system_bin) > 1 & (max(system_h) - min(system_h)) <= 24, by = display_bin]
cat(sprintf("invented readings: %d; in conflict and removed: %d; kept: %d\n", nrow(d), sum(d$conflict), sum(!d$conflict)))

long <- rbind(
  d[, .(clock = "Display time", time = display_h, glucose, conflict, state = "Before cleaning")],
  d[, .(clock = "System time", time = system_h, glucose, conflict, state = "Before cleaning")],
  d[conflict == FALSE, .(clock = "Display time", time = display_h, glucose, conflict, state = "After cleaning")],
  d[conflict == FALSE, .(clock = "System time", time = system_h, glucose, conflict, state = "After cleaning")])
long[, state := factor(state, levels = c("Before cleaning", "After cleaning"))]
long[, status := factor(fifelse(conflict, "In a conflict between the two clocks (removed)", "Kept"),
                        levels = c("Kept", "In a conflict between the two clocks (removed)"))]
breaks <- seq(6, 36, by = 6)
labels <- sprintf("Day %d\n%02d:00", 1 + breaks %/% 24, breaks %% 24)

figure <- ggplot(long, aes(time, glucose, colour = status)) +
  geom_point(size = 0.55) +
  facet_grid(clock ~ state, switch = "y") +
  scale_colour_manual(values = c("grey20", "#D55E00"), drop = FALSE) +
  scale_x_continuous(breaks = breaks, labels = labels, limits = c(5.5, 36.5)) +
  scale_y_continuous(limits = c(60, 280), breaks = seq(80, 280, 40)) +
  labs(x = "Time on the clock of each row (invented readings)", y = "Glucose, mg/dL") +
  guides(colour = guide_legend(override.aes = list(size = 2))) +
  theme_classic(base_size = 9) +
  theme(legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 8),
        strip.background = element_blank(), strip.text = element_text(face = "bold", size = 9), strip.placement = "outside",
        axis.text = element_text(colour = "black", size = 7), panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
        panel.spacing = grid::unit(0.9, "lines"))
ggsave(file.path(out_dir, "Figure_S2_clock_conflict_example.pdf"), figure, width = 7.2, height = 4.4, units = "in")
ggsave(file.path(out_dir, "Figure_S2_clock_conflict_example.png"), figure, width = 7.2, height = 4.4, units = "in", dpi = 300)
cat("written:", file.path(out_dir, "Figure_S2_clock_conflict_example.pdf"), "\n")
