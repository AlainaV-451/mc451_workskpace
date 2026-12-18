#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: setup
library(tidyverse)     # tables and charts
library(v2v)           # theme_v2v() and the course palette
options(scipen = 10)  # long numbers such as timestamps print in full; p-values keep the usual form

analysis <- read_rds("data/twitch_analysis.RDS")  # the table worksheet 1 saved
dir.create("figures", showWarnings = FALSE)        # where every chart is saved

analysis %>%
  count(reaction_only)  # your hand-coded variable made it through
#
#
#
#
#
#
#
#
#
#
#
#
#| label: freq-channel-type
analysis %>%
  count(channel_type) %>%                  # messages per category
  mutate(percent = round(100 * n / sum(n), 1))  # and as a share of all messages
#
#
#
#
#
#
#
#
#
#
#
#| label: freq-viewer-band
analysis %>%
  count(viewer_band) %>%
  mutate(percent = round(100 * n / sum(n), 1))
#
#
#
#
#
#
#
#
#
#
#| label: freq-reaction
analysis %>%
  filter(!is.na(reaction_only)) %>%  # only the thirty coded messages
  count(reaction_only) %>%
  mutate(percent = round(100 * n / sum(n), 1))
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: length-all
analysis %>%
  summarize(
    n      = sum(!is.na(message_length)),
    mean   = mean(message_length, na.rm = TRUE),
    median = median(message_length, na.rm = TRUE),
    sd     = sd(message_length, na.rm = TRUE)
  )
#
#
#
#
#
#
#
#
#
#
#| label: length-by-group
analysis %>%
  filter(!is.na(channel_type)) %>%
  group_by(channel_type) %>%
  summarize(
    n      = n(),
    mean   = mean(message_length, na.rm = TRUE),
    median = median(message_length, na.rm = TRUE),
    sd     = sd(message_length, na.rm = TRUE)
  )

analysis %>%
  filter(!is.na(reaction_only)) %>%
  group_by(reaction_only) %>%
  summarize(
    n      = n(),
    mean   = mean(message_length),
    median = median(message_length),
    sd     = sd(message_length),
    max    = max(message_length)
  )
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: crosstab
analysis %>%
  filter(!is.na(channel_type)) %>%
  count(viewer_band, channel_type) %>%                   # viewer band as the rows, channel type as the columns
  pivot_wider(names_from = channel_type, values_from = n, values_fill = 0)   # one column per channel type
#
#
#
#
#
#
#
#
#
#
#
#| label: crosstab-shares
analysis %>%
  filter(!is.na(channel_type)) %>%
  count(viewer_band, channel_type) %>%
  group_by(viewer_band) %>%                           # shares within each band, not across the table
  mutate(share = round(n / sum(n), 3))
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: fig-band-type
#| fig-alt: "The chart shows the proportion of messages from each viewer band that came from each channel type: gaming and non-gaming."
fig_band_type <- analysis %>%
  filter(!is.na(channel_type)) %>%
  ggplot(aes(x = viewer_band, fill = channel_type)) +
  geom_bar(position = "fill") +                        # every bar scaled to 100%
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_v2v() +
  labs(title   = "Channel type within each viewer band",
       x       = "Viewer band (channel's median viewers)",
       y       = "Share of messages",
       fill    = "Channel type",
       caption = "Source: v2v Twitch corpus, November 18 to 24, 2018. 501 messages with no channel type left out.") +
  theme_v2v()

fig_band_type
ggsave("figures/band-by-type.png", fig_band_type, width = 7, height = 4.5, dpi = 300)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: fig-length-reaction
#| fig-alt: "A boxplot showing message length in characters by message type: commentary and reaction."
fig_length_reaction <- analysis %>%
  filter(!is.na(reaction_only)) %>%
  ggplot(aes(x = reaction_only, y = message_length)) +
  geom_boxplot(outlier.shape = NA) +   # no outlier dots here; the points below show every message
  geom_jitter(width = 0.15, alpha = 0.6) +   # every one of the thirty, shown as a point
  labs(title   = "Message length by message type",
       x       = "Hand-coded message type",
       y       = "Characters",
       caption = "Source: 30 hand-coded messages, 15 each from bobross and giantwaffle.") +
  theme_v2v()

fig_length_reaction
ggsave("figures/length-by-reaction.png", fig_length_reaction, width = 6, height = 4.5, dpi = 300)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| label: fig-own
#| fig-alt: "YOUR TURN: one sentence saying what this chart shows."
# ---- Frequency table: count() and a percent column ----
# Count each channel type, then add each count's share of the total, in percent.
analysis %>%
  count(channel_type, sort = TRUE) %>%
  mutate(percent = round(100 * n / sum(n), 1))
fig_own <- analysis %>%
  ___  # YOUR TURN: the chart the menu writes, with its labs() filled in and + theme_v2v()

fig_own
ggsave("figures/own-choice.png", fig_own, width = 7, height = 4.5, dpi = 300)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
