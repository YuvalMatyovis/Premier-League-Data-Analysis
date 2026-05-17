#קוד לשאלה 1 

library(tidyverse)


# : טעינת הנתונים 
df <- read_csv(file.choose(), skip = 1, show_col_types = FALSE) %>%
  transmute(
    season = as.character(trimws(Season)),
    ftr = FullTimeResult,
    home_pts = case_when(ftr == "H" ~ 3L, ftr == "D" ~ 1L, ftr == "A" ~ 0L),
    away_pts = case_when(ftr == "A" ~ 3L, ftr == "D" ~ 1L, ftr == "H" ~ 0L)
  ) %>%
  drop_na(home_pts, away_pts)

#: חישוב יתרון ביתיות כולל
delta_hat <- mean(df$home_pts) - mean(df$away_pts)

# Bootstrap על כלל המשחקים
set.seed(123)
B <- 10000
boot_deltas <- replicate(B, {
  idx <- sample(nrow(df), replace = TRUE)
  df_sample <- df[idx, ]
  mean(df_sample$home_pts) - mean(df_sample$away_pts)
})

# רווחבר סמך 95%
ci_total <- quantile(boot_deltas, c(0.025, 0.975))

# הדפסת התוצאה
cat("📊 Estimated home advantage (Δ):", round(delta_hat, 3), "\n")
cat("🔎 95% Bootstrap CI: [", round(ci_total[1], 3), ",", round(ci_total[2], 3), "]\n\n")

#  שלב 3: גרף התפלגות Bootstrap עבור כל המשחקים 
tibble(delta = boot_deltas) %>%
  ggplot(aes(x = delta)) +
  geom_density(fill = "#06d6a0", alpha = 0.5, color = "#118ab2", linewidth = 1.2) +
  geom_vline(xintercept = delta_hat, color = "red", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = ci_total[1], color = "black", linetype = "dotted") +
  geom_vline(xintercept = ci_total[2], color = "black", linetype = "dotted") +
  labs(
    title = "Bootstrap Distribution of Overall Home Advantage",
    subtitle = "Δ = mean(Home Points) - mean(Away Points)",
    x = "Δ (Home - Away Points)", y = "Density"
  ) +
  theme_minimal(base_size = 13)

#: חישוב יתרון ביתיות לפי עונה 
season_delta <- df %>%
  group_by(season) %>%
  summarise(delta_t = mean(home_pts) - mean(away_pts), .groups = "drop")

# Bootstrap לפי עונה
boot_ci <- df %>%
  group_by(season) %>%
  nest() %>%
  mutate(ci = map(data, ~{
    d <- .x
    boot_vals <- replicate(B, {
      idx <- sample.int(nrow(d), replace = TRUE)
      dd <- d[idx, ]
      mean(dd$home_pts) - mean(dd$away_pts)
    })
    tibble(
      delta_lo = quantile(boot_vals, 0.025),
      delta_hi = quantile(boot_vals, 0.975)
    )
  })) %>%
  unnest(ci) %>%
  select(season, delta_lo, delta_hi)

# איחוד תוצאות
season_delta <- left_join(season_delta, boot_ci, by = "season") %>%
  arrange(season) %>%
  mutate(season_f = factor(season, levels = season))

# : גרף עמודות לפי עונה עם רווח סמך 
ggplot(season_delta, aes(x = season_f, y = delta_t, fill = delta_t)) +
  geom_col() +
  geom_errorbar(aes(ymin = delta_lo, ymax = delta_hi), width = 0.2, color = "grey25") +
  scale_fill_gradient2(low = "#ef476f", mid = "#ffd166", high = "#06d6a0", midpoint = 0) +
  labs(title = "Seasonal Home Advantage (Average Points per Game)",
       x = "season", y = "Δ points' home-away)", fill = "Δ") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



#קוד שאלה 2 

## 2) חישוב Goals per Match לכל עונה
season_gpm <- df_raw %>%
  transmute(
    Season = as.character(Season),
    g = as.numeric(FullTimeHomeGoals) + as.numeric(FullTimeAwayGoals)
  ) %>%
  group_by(Season) %>%
  summarise(gpm = mean(g, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    year = as.numeric(substr(Season, 1, 4))
  ) %>%
  arrange(year)

## חישוב מתאם פירסון בין שנה ל-GPM
cor_hat <- cor(season_gpm$year, season_gpm$gpm, method = "pearson")

## Bootstrap למתאם פירסון (B=2000)
set.seed(123)
B <- 2000
boot_cors <- replicate(B, {
  idx <- sample(nrow(season_gpm), replace = TRUE)
  cor(season_gpm$year[idx], season_gpm$gpm[idx], method = "pearson")
})

cor_ci <- quantile(boot_cors, c(0.025, 0.975))

## גרף 1: גרף עמודות
overall_mean <- mean(season_gpm$gpm, na.rm = TRUE)

ggplot(season_gpm, aes(x = year, y = gpm, fill = gpm)) +
  geom_col(width = 0.85) +
  geom_hline(yintercept = overall_mean, linetype = "dashed", color = "grey35") +
  annotate(
    "text",
    x = min(season_gpm$year) + 0.5,
    y = overall_mean,
    label = sprintf("aavarage: %.2f", overall_mean),
    vjust = -0.6, size = 3, color = "grey20"
  ) +
  scale_fill_gradient2(low = "#ef476f", mid = "#ffd166", high = "#06d6a0",
                       midpoint = overall_mean) +
  labs(title = "Average Goals per Game by Season",
       x = "Season Start Year", y = "Goals per Match", fill = "GPM") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

## גרף 2: פיזור צבעוני + קו מגמה ליניארי + הצגת מתאם פירסון עם Bootstrap CI
ggplot(season_gpm, aes(x = year, y = gpm, color = gpm)) +
  geom_point(size = 2.6) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2, color = "#118ab2") +
  scale_color_gradient2(low = "#118ab2", mid = "#ffd166", high = "#06d6a0",
                        midpoint = mean(season_gpm$gpm, na.rm = TRUE)) +
  labs(title = "Long-Term Trend in Goals per Game",
       x = "Season Start Year", y = "Goals per Match", color = "GPM") +
  annotate("text", 
           x = min(season_gpm$year) + 2, 
           y = max(season_gpm$gpm) - 0.2,
           label = sprintf("Pearson r = %.3f\n ", cor_hat, cor_ci[1], cor_ci[2]),
           hjust = 0, size = 4, color = "black") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())


#קוד שאלה 3 

# 2: הגדרת עמודות רלוונטיות 
col_home <- "HomeTeam"
col_away <- "AwayTeam"
col_ftr  <- "FullTimeResult"
col_htr  <- "HalfTimeResult"
col_hthg <- "HalfTimeHomeGoals"
col_htag <- "HalfTimeAwayGoals"

# : המרת שערי מחצית למספרים 
hthg <- as.numeric(df[[col_hthg]])
htag <- as.numeric(df[[col_htag]])

#  : בדיקת פיגור במחצית 
home_trailed <- ifelse(!is.na(hthg) & !is.na(htag), hthg < htag, df[[col_htr]] == "A")
away_trailed <- ifelse(!is.na(hthg) & !is.na(htag), htag < hthg, df[[col_htr]] == "H")

#  : יצירת טבלאות נפרדות לבית וחוץ 
home <- tibble(
  team = df[[col_home]],
  trailed_ht = home_trailed,
  won_ft = df[[col_ftr]] == "H"
)
away <- tibble(
  team = df[[col_away]],
  trailed_ht = away_trailed,
  won_ft = df[[col_ftr]] == "A"
)

team_games <- bind_rows(home, away)

#  : חישוב מהפכים לכל קבוצה 
team_trail <- team_games %>%
  filter(trailed_ht) %>%
  group_by(team) %>%
  summarise(
    n_trail   = n(),
    n_convert = sum(won_ft),
    .groups = "drop"
  ) %>%
  mutate(rate = n_convert / n_trail)

#  : ממוצע וחציון כללי 
median_rate <- median(team_trail$rate, na.rm = TRUE)
mean_rate <- mean(team_trail$rate, na.rm = TRUE)

#: סינון ל-20 הקבוצות המובילות עם מינימום 30 משחקים בפיגור 
top20 <- team_trail %>%
  filter(n_trail >= 30) %>%
  arrange(desc(rate), desc(n_trail)) %>%
  slice_head(n = 20)

#  : צבעים לקבוצות 
team_colors <- c(
  "Man United"  = "red",
  "Chelsea"     = "blue",
  "Arsenal"     = "red",
  "Tottenham"   = "navy",
  "Liverpool"   = "red",
  "Brentford"   = "red",
  "Man City"    = "skyblue",
  "Wolves"      = "orange",
  "Bournemouth" = "darkred",
  "Ipswich"     = "blue",
  "Portsmouth"  = "blue",
  "West Ham"    = "purple",
  "Fulham"      = "black",
  "Leeds"       = "yellow",
  "Newcastle"   = "black",
  "Reading"     = "blue",
  "Everton"     = "blue",
  "Blackburn"   = "blue",
  "Aston Villa" = "purple",
  "Leicester"   = "blue"
) %>% 
  .[names(.) %in% top20$team]

#  : המרת שם קבוצה למחרוזת (למניעת שגיאות) 
top20 <- top20 %>% mutate(team = as.character(team))

#  : גרף שיעור מהפכים 
ggplot(top20, aes(x = reorder(team, rate), y = rate, fill = team)) +
  geom_col() +
  
  # קו חציון
  geom_hline(yintercept = median_rate, linetype = "dashed", color = "darkgreen", linewidth = 1.2) +
  geom_label(
    aes(x = Inf, y = median_rate, label = paste0("Median: ", scales::percent(median_rate, accuracy = 0.1))),
    color = "darkgreen", fill = "white", size = 4, label.size = 0,
    hjust = 1.1, vjust = -0.5, inherit.aes = FALSE
  ) +
  
  # קו ממוצע
  geom_hline(yintercept = mean_rate, linetype = "dotted", color = "blue", linewidth = 1.2) +
  geom_label(
    aes(x = Inf, y = mean_rate, label = paste0("Mean: ", scales::percent(mean_rate, accuracy = 0.1))),
    color = "blue", fill = "white", size = 4, label.size = 0,
    hjust = 1.1, vjust = 1.5, inherit.aes = FALSE
  ) +
  
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = team_colors) +
  labs(
    title = "Top 20 Teams with Highest Comeback Rates (Trailing at Halftime)",
    x = NULL,
    y = "Comeback Rate (Win after HT Deficit)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# : הדפסת טבלה של הקבוצות 
top20 %>%
  mutate(
    `Matches Trailed` = n_trail,
    `Comeback Wins` = n_convert,
    `Comeback Rate (%)` = round(rate * 100, 1)
  ) %>%
  select(Team = team, `Matches Trailed`, `Comeback Wins`, `Comeback Rate (%)`) %>%
  print(n = Inf)




#קוד לשאלה 4
library(ggrepel)


#חלוקה לתקופות מקצעויות 
df2 <- df_raw2 %>%
  mutate(
    RowID = row_number(),
    SeasonIndex = floor((RowID - 1) / 380) + 1,
    Matchweek   = floor((RowID - 1) %% 380 / 10) + 1,
    Goals       = as.numeric(FullTimeHomeGoals) + as.numeric(FullTimeAwayGoals),
    Period = case_when(
      Matchweek >=  1 & Matchweek <=  7 ~ "Opening Phase (1–7, Aug–Sep)",
      Matchweek >=  8 & Matchweek <= 14 ~ "Consolidation (8–14, Oct–Nov)",
      Matchweek >= 15 & Matchweek <= 21 ~ "Festive Period (15–21, Dec)",
      Matchweek >= 22 & Matchweek <= 28 ~ "Wear & Tear (22–28, Jan–Feb)",
      Matchweek >= 29 & Matchweek <= 38 ~ "Run-in (29–38, Mar–May)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Period), !is.na(Goals))

period_cols <- c(
  "Opening Phase (1–7, Aug–Sep)"    = "#4e79a7",
  "Consolidation (8–14, Oct–Nov)"   = "#59a14f",
  "Festive Period (15–21, Dec)"     = "#e15759",
  "Wear & Tear (22–28, Jan–Feb)"    = "#f28e2b",
  "Run-in (29–38, Mar–May)"         = "#b07aa1"
)

pie_phase <- df2 %>%
  group_by(Period) %>%
  summarise(
    total_goals = sum(Goals, na.rm = TRUE),
    n_matches   = n(),
    avg_goals   = mean(Goals, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prop    = total_goals / sum(total_goals),
    percent = round(prop * 100, 1),
    label   = paste0(percent, "% | ", round(avg_goals, 2), " goals/match")
  ) %>%
  arrange(desc(Period)) %>%
  mutate(ypos = cumsum(total_goals) - total_goals/2)  # למיקום טקסט

ggplot(pie_phase, aes(x = "", y = total_goals, fill = Period)) +
  geom_col(color = "white", width = 1) +
  coord_polar(theta = "y") +
  geom_text_repel(
    aes(y = ypos, label = label),
    size = 3.5,
    color = "white",
    box.padding = 0.4,
    point.padding = 0.4,
    segment.color = NA
  ) +
  scale_fill_manual(values = period_cols) +
  labs(
    title = "Share of Total Goals by Season Phase",
    subtitle = "Labels show % of total goals and average goals per match",
    fill = "Season Phase"
  ) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10)
  )

# קוד לשאלה 5 
library(dplyr)
library(ggplot2)



#: חישוב משתנים חדשים – סך כרטיסים אדומים, שנה, תקופה, בלוק
df <- df %>%
  mutate(
    TotalRedCards = as.numeric(HomeRedCards) + as.numeric(AwayRedCards),
    year = as.numeric(substr(Season, 1, 4)),
    # חלוקה לשתי תקופות
    period = if_else(year >= 2019, "2019-20 onwards", "Up to 2018-19"),
    # חלוקה לבלוקים של חמש שנים
    five_year_block = floor((year - min(year, na.rm = TRUE)) / 5) * 5 + min(year, na.rm = TRUE)
  )


# חלק ראשון: ניתוח לפי תקופות (לפני/אחרי 2019/20)

summary_period <- df %>%
  group_by(period) %>%
  summarise(
    avg_red_cards = mean(TotalRedCards, na.rm = TRUE),
    .groups = 'drop'
  )

# הצגת טבלה לפי תקופות
print(summary_period)

# גרף לפי תקופות
ggplot(summary_period, aes(x = period, y = avg_red_cards, fill = period)) +
  geom_col() +
  labs(
    title = "Average Red Cards per Match",
    subtitle = "Comparison between periods before and after 2019/20",
    x = "Period",
    y = "Avg Red Cards",
    fill = "Period"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Up to 2018-19" = "darkred", "2019-20 onwards" = "red"))


# חלק שני: ניתוח לפי בלוקים של חמש שנים

summary_blocks <- df %>%
  group_by(five_year_block) %>%
  summarise(
    avg_red_cards = mean(TotalRedCards, na.rm = TRUE),
    .groups = 'drop'
  )

# הצגת טבלה לפי בלוקים
print(summary_blocks)

# גרף לפי בלוקים של 5 שנים
ggplot(summary_blocks, aes(x = as.factor(five_year_block), y = avg_red_cards, fill = as.factor(five_year_block))) +
  geom_col() +
  labs(
    title = "Average Red Cards per Match in 5-Year Blocks",
    subtitle = "Distribution from 2000 to 2025",
    x = "5-Year Blocks",
    y = "Avg Red Cards",
    fill = "Season Block"
  ) +
  theme_minimal() +
  scale_fill_viridis_d()


