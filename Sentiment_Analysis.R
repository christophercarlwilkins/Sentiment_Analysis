# =============================================================================
# Texas School Choice Legislation — Sentiment & Campaign Analysis
# Datasets:  SB 2 Witness List  |  HB 3 Public Comments
# Research:  1. Sentiment by stance (support / oppose)
#            2. Sentiment by geography (city)
#            3. Anti-voucher campaign tools (themes, quotes, targeting)
# Run:       Source this file — Shiny dashboard launches at the bottom.
# =============================================================================


# -----------------------------------------------------------------------------
# 0. PACKAGES
# -----------------------------------------------------------------------------

required_pkgs <- c(
  "tidyverse", "tidytext", 
  "tigris", "sf", "tmaptools",
  "shiny", "shinydashboard", "plotly", "DT", "leaflet",
  "scales", "ggtext", "glue", "janitor"
)

new_pkgs <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]

#if (length(new_pkgs)) install.packages(new_pkgs, dependencies = TRUE)

library(tidyverse)
library(tidytext)
#library(textdata)
library(tigris)
library(sf)
library(tmaptools)
library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(leaflet)
library(scales)
library(ggtext)
library(glue)
library(janitor)

options(tigris_use_cache = TRUE)

getwd()
list.files()

# -----------------------------------------------------------------------------
# 1. LOAD DATA
# Expects both CSVs in the same folder as this script (the project directory).
# -----------------------------------------------------------------------------

sb2_raw <- read_csv("SB2_witnesses.csv")             %>% clean_names()
hb3_raw <- read_csv("hb3_public_comments_clean.csv") %>%
  clean_names() %>%
  rename(any_of(c(comment     = "raw_comment",   # normalises column names
                  affiliation = "role_affil")))   # across both CSV versions


# -----------------------------------------------------------------------------
# 2. CLEAN & STANDARDIZE
# Both datasets are reshaped to share: uid, source, name, stance, city,
# state, text — so they can be stacked and analysed together.
# -----------------------------------------------------------------------------

# ---- SB2: Witnesses ----
# No free-text comments; use role + organisation as the text proxy.
sb2_clean <- sb2_raw %>%
  mutate(
    stance = case_when(
      position_category == "For"     ~ "support",
      position_category == "Against" ~ "oppose",
      TRUE                           ~ "unclear"
    ),
    stance = factor(stance, levels = c("support", "oppose", "unclear")),
    city   = str_to_title(str_trim(city)),
    state  = str_to_upper(str_trim(state)),
    text   = str_squish(paste(role_title, organization, sep = " ")),
    text   = str_replace_all(text, "\\bNA\\b", ""),
    source = "SB2 Witness",
    doc_id = row_number()
  ) %>%
  select(doc_id, source, name = full_name, stance, city, state, text,
         testified_in_person, position)

# ---- HB3: Public comments ----
# BUG FIX: use .data$comment to avoid clash with base R comment() function.
hb3_clean <- hb3_raw %>%
  slice(-1) %>%                        # drop document-header metadata row
  mutate(
    stance = factor(stance, levels = c("support", "oppose", "unclear")),
    city   = str_to_title(str_trim(city)),
    state  = "TX",
    text   = str_squish(.data$comment), # .data$ prevents base R name clash
    source = "HB3 Comment",
    doc_id = row_number()
  ) %>%
  select(doc_id, source, name, stance, city, state, text, affiliation)

# ---- Combined dataset ----
combined <- bind_rows(
  sb2_clean %>% select(doc_id, source, name, stance, city, state, text),
  hb3_clean %>% select(doc_id, source, name, stance, city, state, text)
) %>%
  filter(!is.na(text), nchar(text) > 10) %>%
  mutate(uid = row_number())

cat("SB2 witnesses:", nrow(sb2_clean), "\n")
cat("HB3 comments: ", nrow(hb3_clean), "\n")
cat("Combined:     ", nrow(combined),  "\n")


# -----------------------------------------------------------------------------
# 3. TOKENISE & LOAD LEXICONS
# NOTE: textdata prompts for licence acceptance on first run —
# run this section interactively once, then it caches automatically.
# -----------------------------------------------------------------------------

tokens <- combined %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") %>%
  filter(!str_detect(word, "^[0-9]+$"), nchar(word) > 2)

lex_afinn <- read_csv("lexicon_afinn.csv", show_col_types = FALSE)
lex_bing  <- read_csv("lexicon_bing.csv",  show_col_types = FALSE)
lex_nrc   <- read_csv("lexicon_nrc.csv",   show_col_types = FALSE)


# -----------------------------------------------------------------------------
# 4. SENTIMENT SCORING
# -----------------------------------------------------------------------------

# ---- AFINN: net score per document ----
afinn_scores <- tokens %>%
  inner_join(lex_afinn, by = "word") %>%
  group_by(uid, source, stance, city, state) %>%
  summarise(
    afinn_score  = sum(value),
    word_count   = n(),
    afinn_per100 = (afinn_score / word_count) * 100,
    .groups = "drop"
  )

# ---- Bing: positive / negative counts per document ----
bing_scores <- tokens %>%
  inner_join(lex_bing, by = "word") %>%
  count(uid, source, stance, city, state, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n,
              values_fill = 0, names_prefix = "bing_") %>%
  mutate(
    bing_total   = bing_positive + bing_negative,
    bing_net     = bing_positive - bing_negative,
    bing_pct_pos = bing_positive / bing_total
  )

# ---- NRC: emotion counts per document (wide) ----
nrc_wide <- tokens %>%
  inner_join(lex_nrc, by = "word") %>%
  count(uid, source, stance, city, state, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n,
              values_fill = 0, names_prefix = "nrc_")

# ---- Master scored dataset ----
scored <- combined %>%
  left_join(
    afinn_scores %>% select(uid, afinn_score, afinn_per100, word_count),
    by = "uid"
  ) %>%
  left_join(
    bing_scores %>% select(uid, bing_net, bing_pct_pos, bing_total),
    by = "uid"
  ) %>%
  left_join(
    nrc_wide %>% select(uid, starts_with("nrc_")),
    by = "uid"
  )

# -----------------------------------------------------------------------------
# 5. SENTIMENT BY STANCE
# -----------------------------------------------------------------------------

stance_afinn <- afinn_scores %>%
  group_by(source, stance) %>%
  summarise(
    mean_afinn = mean(afinn_score, na.rm = TRUE),
    se         = sd(afinn_score,   na.rm = TRUE) / sqrt(n()),
    n          = n(),
    .groups    = "drop"
  )

nrc_stance <- tokens %>%
  inner_join(lex_nrc, by = "word") %>%
  filter(!sentiment %in% c("positive", "negative"),
         stance %in% c("support", "oppose")) %>%
  count(stance, sentiment) %>%
  group_by(stance) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup()


# -----------------------------------------------------------------------------
# 6. SENTIMENT BY GEOGRAPHY
# -----------------------------------------------------------------------------

city_afinn <- afinn_scores %>%
  filter(source == "HB3 Comment", !is.na(city)) %>%
  group_by(city) %>%
  summarise(
    mean_afinn = mean(afinn_score, na.rm = TRUE),
    n          = n(),
    .groups    = "drop"
  ) %>%
  filter(n >= 10)

city_stance <- hb3_clean %>%
  filter(!is.na(city)) %>%
  count(city, stance) %>%
  group_by(city) %>%
  mutate(total = sum(n), pct = n / total) %>%
  ungroup() %>%
  filter(total >= 10)


# -----------------------------------------------------------------------------
# 7. CAMPAIGN: ARGUMENT THEME TAGGING  (anti-voucher / public school side)
# -----------------------------------------------------------------------------

themes <- list(
  "Funding Diversion" = c(
    "divert", "diverts", "diverted", "drain", "drains", "drained",
    "defund", "underfund", "underfunded", "takes money", "take money",
    "public dollars", "taxpayer dollars", "tax dollars", "public funds",
    "per pupil", "per-pupil", "allotment", "basic allotment"
  ),
  "Accountability" = c(
    "accountab", "oversight", "transparency", "unregulated",
    "no accountability", "not accountable", "uncertified",
    "certified teacher", "standardized test", "teks", "audit"
  ),
  "Rural Access" = c(
    "rural", "small town", "small school", "remote",
    "no private school", "county", "counties", "distance",
    "miles away", "1a", "2a", "class a"
  ),
  "Special Needs" = c(
    "special ed", "special education", "special needs", "disability",
    "disabilities", "iep", "504", "autism", "dyslexia",
    "learning disab", "sped", "deny", "denied", "can be denied"
  ),
  "Teacher Pay" = c(
    "teacher pay", "teacher salary", "teacher salaries",
    "teacher retention", "teacher shortage", "teachers leaving",
    "underpaid", "pay teachers", "teacher raise", "compensation"
  ),
  "Choice Already Exists" = c(
    "already have choice", "choice already", "can already choose",
    "charter school", "magnet school", "open enrollment",
    "homeschool", "home school"
  ),
  "Wealthy Benefit" = c(
    "wealthy", "rich", "affluent", "already afford", "can afford",
    "subsidy for", "tax break", "benefit the rich", "helps wealthy",
    "low income", "low-income", "inequit", "inequalit",
    "privilege", "segregat"
  ),
  "Constitutional / Religious" = c(
    "constitution", "unconstitutional", "article vii",
    "separation of church", "church and state", "establishment clause",
    "first amendment", "religious school", "sectarian",
    "faith-based", "parochial"
  ),
  "Evidence: Other States" = c(
    "arizona", "florida", "indiana", "ohio", "wisconsin",
    "nebraska", "illinois", "failed in", "doesn't work",
    "studies show", "research shows", "no evidence",
    "academic outcomes", "negative effect"
  )
)

# Opposition comments only
oppose <- hb3_clean %>%
  filter(stance == "oppose", !is.na(text), nchar(text) > 50) %>%
  mutate(uid_opp = row_number())

# Tag each theme as a logical column
for (theme_name in names(themes)) {
  oppose[[paste0("theme_", make.names(theme_name))]] <-
    str_detect(str_to_lower(oppose$text),
               paste(themes[[theme_name]], collapse = "|"))
}

theme_cols <- names(oppose)[str_detect(names(oppose), "^theme_")]

# Long-form counts
oppose_themes_long <- oppose %>%
  pivot_longer(cols = all_of(theme_cols),
               names_to = "theme", values_to = "present") %>%
  filter(present) %>%
  mutate(theme = str_remove(theme, "^theme_") %>%
           str_replace_all("\\.", " ") %>% str_squish())

theme_freq <- oppose_themes_long %>%
  count(theme, sort = TRUE) %>%
  mutate(pct = n / nrow(oppose), theme = reorder(theme, n))


# -----------------------------------------------------------------------------
# 8. CAMPAIGN: TF-IDF — MOST DISTINCTIVE OPPOSITION LANGUAGE
# -----------------------------------------------------------------------------

tfidf_bigram <- hb3_raw %>%
  slice(-1) %>%
  filter(stance %in% c("support", "oppose"), !is.na(.data$comment)) %>%
  unnest_tokens(bigram, .data$comment, token = "ngrams", n = 2) %>%
  separate(bigram, c("w1", "w2"), sep = " ") %>%
  filter(!w1 %in% stop_words$word, !w2 %in% stop_words$word,
         !str_detect(w1, "^[0-9]+$"), !str_detect(w2, "^[0-9]+$")) %>%
  unite(bigram, w1, w2, sep = " ") %>%
  count(stance, bigram) %>%
  bind_tf_idf(bigram, stance, n) %>%
  filter(stance == "oppose") %>%
  slice_max(tf_idf, n = 30)

tfidf_trigram <- hb3_raw %>%
  slice(-1) %>%
  filter(stance %in% c("support", "oppose"), !is.na(.data$comment)) %>%
  unnest_tokens(trigram, .data$comment, token = "ngrams", n = 3) %>%
  separate(trigram, c("w1", "w2", "w3"), sep = " ") %>%
  filter(!w1 %in% stop_words$word, !w3 %in% stop_words$word,
         !str_detect(w1, "^[0-9]+$"), !str_detect(w3, "^[0-9]+$")) %>%
  unite(trigram, w1, w2, w3, sep = " ") %>%
  count(stance, trigram) %>%
  bind_tf_idf(trigram, stance, n) %>%
  filter(stance == "oppose") %>%
  slice_max(tf_idf, n = 20)

tfidf_unigram <- hb3_raw %>%
  slice(-1) %>%
  filter(stance %in% c("support", "oppose"), !is.na(.data$comment)) %>%
  unnest_tokens(word, .data$comment) %>%
  anti_join(stop_words, by = "word") %>%
  filter(!str_detect(word, "^[0-9]+$"), nchar(word) > 2) %>%
  count(stance, word) %>%
  bind_tf_idf(word, stance, n) %>%
  filter(stance == "oppose") %>%
  slice_max(tf_idf, n = 40)


# -----------------------------------------------------------------------------
# 9. CAMPAIGN: QUOTE BANK
# Top 5 most emotionally intense quotes per argument theme.
# -----------------------------------------------------------------------------

afinn_oppose <- oppose %>%
  unnest_tokens(word, text) %>%
  inner_join(lex_afinn, by = "word") %>%
  group_by(uid_opp) %>%
  summarise(afinn_intensity = abs(sum(value)), .groups = "drop")

oppose_scored <- oppose %>%
  left_join(afinn_oppose, by = "uid_opp") %>%
  mutate(
    comment_len = nchar(text),
    quote_clean = if_else(nchar(text) <= 500, text,
                          paste0(str_sub(text, 1, 497), "..."))
  )

quote_bank <- map_dfr(names(themes), function(theme_name) {
  pattern <- paste(themes[[theme_name]], collapse = "|")
  oppose_scored %>%
    filter(str_detect(str_to_lower(text), pattern),
           comment_len >= 80, comment_len <= 1500) %>%
    arrange(desc(afinn_intensity)) %>%
    slice_head(n = 5) %>%
    mutate(
      theme    = theme_name,
      speaker  = coalesce(name, "Anonymous"),
      location = coalesce(city, "Texas")
    ) %>%
    select(theme, speaker, location, quote_clean, afinn_intensity, comment_len)
})


# -----------------------------------------------------------------------------
# 10. CAMPAIGN: GEOGRAPHIC TARGETING
# Composite score: oppose volume (40%) + oppose rate (35%) + intensity (25%)
# -----------------------------------------------------------------------------

city_stats <- hb3_raw %>%
  slice(-1) %>%
  filter(!is.na(city)) %>%
  mutate(city = str_to_title(str_trim(city))) %>%
  count(city, stance) %>%
  pivot_wider(names_from = stance, values_from = n, values_fill = 0) %>%
  mutate(
    total       = support + oppose + unclear,
    oppose_pct  = oppose / total,
    support_pct = support / total
  ) %>%
  filter(total >= 10)

city_intensity <- oppose_scored %>%
  filter(!is.na(city), !is.na(afinn_intensity)) %>%
  group_by(city) %>%
  summarise(mean_intensity = mean(afinn_intensity, na.rm = TRUE),
            .groups = "drop")

city_targeting <- city_stats %>%
  left_join(city_intensity, by = "city") %>%
  mutate(
    vol_score       = scales::rescale(oppose,         to = c(0, 1)),
    rate_score      = scales::rescale(oppose_pct,     to = c(0, 1)),
    intensity_score = scales::rescale(mean_intensity, to = c(0, 1)),
    target_score    = (vol_score * 0.40) +
                      (rate_score * 0.35) +
                      (intensity_score * 0.25)
  ) %>%
  arrange(desc(target_score))

top_targets <- city_targeting %>%
  slice_head(n = 20) %>%
  mutate(priority = case_when(
    row_number() <= 5  ~ "Tier 1 — Mobilize",
    row_number() <= 12 ~ "Tier 2 — Persuade",
    TRUE               ~ "Tier 3 — Monitor"
  ))


# -----------------------------------------------------------------------------
# 11. GIS EXPORT  (uncomment to run — requires geocoding once)
# -----------------------------------------------------------------------------

geocode_targets <- function(df) {
  df %>%
    mutate(
      coords = map(paste(city, "Texas, USA"), ~{
        tryCatch({
          result <- geocode_OSM(.x, as.sf = FALSE)
          if (is.null(result) || length(result$coords) == 0) {
            list(x = NA_real_, y = NA_real_)
          } else {
            result$coords
          }
        }, error = function(e) {
          list(x = NA_real_, y = NA_real_)
        })
      }),
      lon = map_dbl(coords, ~ifelse(is.null(.x[["x"]]), NA_real_, .x[["x"]])),
      lat = map_dbl(coords, ~ifelse(is.null(.x[["y"]]), NA_real_, .x[["y"]]))
    ) %>%
    select(-coords)
}
# FIRST RUN — uncomment these two lines, run once, then re-comment:

#city_geo <- geocode_targets(city_targeting)
#write_csv(city_geo, "city_targeting_geo.csv")

# ALL SUBSEQUENT RUNS — load from the saved file:
city_geo <- read_csv("city_targeting_geo.csv")
#
# Export formats:
# city_sf <- city_geo %>%
#    filter(!is.na(lon), !is.na(lat)) %>%
#    st_as_sf(coords = c("lon", "lat"), crs = 4326)
#  st_write(city_sf, "campaign_targets.geojson", delete_dsn = TRUE)
#  st_write(city_sf, "campaign_targets.shp",     delete_dsn = TRUE)
#  write_csv(city_geo, "campaign_targets.csv")

# =============================================================================
# 12. SHINY DASHBOARD
# Nine tabs — one app. Source this file to launch.
# =============================================================================

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "TX School Choice — Analysis"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview",            tabName = "overview",  icon = icon("chart-bar")),
      menuItem("Sentiment by Stance", tabName = "stance",    icon = icon("balance-scale")),
      menuItem("Sentiment by City",   tabName = "geo_sent",  icon = icon("city")),
      menuItem("NRC Emotions",        tabName = "nrc",       icon = icon("brain")),
      menuItem("Argument Themes",     tabName = "themes",    icon = icon("bullhorn")),
      menuItem("Quote Bank",          tabName = "quotes",    icon = icon("quote-left")),
      menuItem("Key Phrases",         tabName = "phrases",   icon = icon("search")),
      menuItem("Target Cities",       tabName = "targets",   icon = icon("map-marker-alt")),
      menuItem("Data Explorer",       tabName = "data",      icon = icon("table"))
    ),
    hr(),
    selectInput("bill_filter", "Dataset:",
                choices  = c("Both", "SB2 Witness", "HB3 Comment"),
                selected = "Both"),
    checkboxGroupInput("stance_filter", "Stance:",
                       choices  = c("support", "oppose", "unclear"),
                       selected = c("support", "oppose", "unclear"))
  ),

  dashboardBody(

    tags$head(tags$style(HTML("
      .quote-card {
        background: #f8f9fa;
        border-left: 4px solid #1A3A5C;
        padding: 12px 16px;
        margin-bottom: 12px;
        border-radius: 0 4px 4px 0;
        font-style: italic;
        line-height: 1.6;
      }
      .quote-meta {
        font-style: normal;
        font-size: 0.85em;
        color: #666;
        margin-top: 6px;
      }
    "))),

    tabItems(

      # ------------------------------------------------------------------ #
      # TAB 1: OVERVIEW                                                     #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("vb_total", width = 3),
                valueBoxOutput("vb_support", width = 3),
                valueBoxOutput("vb_oppose", width = 3),
                valueBoxOutput("vb_unclear", width = 3)
              ),
        fluidRow(
          box(title = "AFINN Score Distribution by Dataset",
              width = 6, status = "primary",
              plotlyOutput("hist_afinn")),
          box(title = "Bing Sentiment: Positive vs. Negative Words",
              width = 6, status = "primary",
              plotlyOutput("bar_bing_overall"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 2: SENTIMENT BY STANCE                                         #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "stance",
        fluidRow(
          box(title = "Mean AFINN Score by Stance",
              width = 6, status = "primary",
              plotlyOutput("bar_afinn_stance")),
          box(title = "Bing Net Sentiment by Stance",
              width = 6, status = "primary",
              plotlyOutput("box_bing_stance"))
        ),
        fluidRow(
          box(title = "Top Sentiment Words by Stance (HB3)",
              width = 12, status = "info",
              plotlyOutput("bar_top_words", height = "480px"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 3: SENTIMENT BY CITY                                           #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "geo_sent",
        fluidRow(
          box(title = "Mean AFINN Score — Top & Bottom 15 Cities",
              width = 12, status = "primary",
              plotlyOutput("bar_city_afinn", height = "450px"))
        ),
        fluidRow(
          box(title = "Opposition Rate vs. Comment Volume by City",
              width = 12, status = "info",
              plotlyOutput("scatter_city_oppose", height = "400px"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 4: NRC EMOTIONS                                                #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "nrc",
        fluidRow(
          box(title = "Emotion Profile: Support vs. Oppose",
              width = 8, status = "primary",
              plotlyOutput("bar_nrc_compare", height = "420px")),
          box(title = "Dominant Emotion per Document",
              width = 4, status = "info",
              plotlyOutput("pie_dominant_nrc"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 5: ARGUMENT THEMES  (campaign)                                 #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "themes",
        fluidRow(
          valueBox(nrow(oppose),     "Opposition Comments",
                   icon = icon("users"),      color = "blue",       width = 4),
          valueBox(nrow(theme_freq), "Argument Themes",
                   icon = icon("list"),       color = "navy",       width = 4),
          valueBox(nrow(quote_bank), "Quotes in Bank",
                   icon = icon("quote-left"), color = "light-blue", width = 4)
        ),
        fluidRow(
          box(title = "How Often Each Argument Appears",
              width = 7, status = "primary",
              plotlyOutput("plot_themes", height = "420px")),
          box(title = "What Each Theme Captures",
              width = 5, status = "info",
              tableOutput("table_theme_desc"))
        ),
        fluidRow(
          box(title = "Which Arguments Appear Together?",
              width = 12, status = "primary",
              plotlyOutput("plot_cooccurrence", height = "360px"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 6: QUOTE BANK  (campaign)                                      #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "quotes",
        fluidRow(
          box(title = "Filters", width = 3, status = "primary",
            selectInput("quote_theme", "Argument Theme:",
                        choices  = c("All", sort(unique(quote_bank$theme))),
                        selected = "All"),
            sliderInput("quote_intensity", "Min. Emotional Intensity:",
                        min   = 0,
                        max   = max(quote_bank$afinn_intensity, na.rm = TRUE),
                        value = 0, step = 1),
            hr(),
            p(em("Sorted by emotional intensity. Use as testimonials,
                  social posts, or direct-mail copy.")),
            downloadButton("dl_quotes", "Download Quote Bank (.csv)",
                           class = "btn-primary btn-sm")
          ),
          box(title = "Representative Opposition Quotes",
              width = 9, status = "primary",
              uiOutput("quote_cards"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 7: KEY PHRASES  (campaign)                                     #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "phrases",
        fluidRow(
          box(title = "Most Distinctive Bigrams vs. Support Comments",
              width = 6, status = "danger",
              plotlyOutput("plot_bigrams",  height = "420px")),
          box(title = "Most Distinctive Trigrams vs. Support Comments",
              width = 6, status = "danger",
              plotlyOutput("plot_trigrams", height = "420px"))
        ),
        fluidRow(
          box(title = "Most Distinctive Single Words",
              width = 12, status = "warning",
              plotlyOutput("plot_unigrams", height = "320px"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 8: TARGET CITIES  (campaign)                                   #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "targets",
        fluidRow(
          box(title = "Priority Target Cities",
              width = 5, status = "primary",
              fluidRow(
                column(4, div(style = "background:#1A3A5C;color:white;padding:6px;
                               text-align:center;border-radius:4px;margin:4px;",
                              "Tier 1: Mobilize")),
                column(4, div(style = "background:#4A90D9;color:white;padding:6px;
                               text-align:center;border-radius:4px;margin:4px;",
                              "Tier 2: Persuade")),
                column(4, div(style = "background:#A8C8E8;color:#333;padding:6px;
                               text-align:center;border-radius:4px;margin:4px;",
                              "Tier 3: Monitor"))
              ),
              br(),
              DTOutput("table_targets")),
          box(title = "Interactive Map",
              width = 7, status = "primary",
              leafletOutput("map_targets", height = "420px"),
              p(em("Uncomment geocoding in Section 11 to populate."),
                style = "font-size:0.82em;color:#999;margin-top:4px;"))
        ),
        fluidRow(
          box(title = "Oppose Rate vs. Volume  (bubble size = emotional intensity)",
              width = 12, status = "info",
              plotlyOutput("plot_geo_scatter", height = "380px"))
        )
      ),

      # ------------------------------------------------------------------ #
      # TAB 9: DATA EXPLORER                                               #
      # ------------------------------------------------------------------ #
      tabItem(tabName = "data",
        fluidRow(
          box(title = "Full Scored Dataset", width = 12,
              DTOutput("table_scored"))
        )
      )

    ) # end tabItems
  )   # end dashboardBody
)     # end dashboardPage


# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {

  # ---- Reactive filtered data (respects sidebar filters) ----
  filtered <- reactive({
    df <- scored
    if (input$bill_filter != "Both")
      df <- df %>% filter(source == input$bill_filter)
    df %>% filter(stance %in% input$stance_filter)
  })

  filtered_tokens <- reactive({
    df <- tokens
    if (input$bill_filter != "Both")
      df <- df %>% filter(source == input$bill_filter)
    df %>% filter(stance %in% input$stance_filter)
  })

  # ===== TAB 1: OVERVIEW ===================================================

  output$vb_total <- renderValueBox(
    valueBox(comma(nrow(filtered())), "Total Records",
             icon = icon("users"), color = "blue")
    )
  
  output$vb_support <- renderValueBox(
    valueBox(comma(sum(filtered()$stance == "support", na.rm = TRUE)),
             "Support", icon = icon("thumbs-up"), color = "green")
    )

  output$vb_oppose <- renderValueBox(
    valueBox(comma(sum(filtered()$stance == "oppose", na.rm = TRUE)),
             "Oppose", icon = icon("thumbs-down"), color = "red")
    )
  
  output$vb_unclear <- renderValueBox(
    valueBox(
      comma(sum(filtered()$stance == "unclear", na.rm = TRUE)),
      "Unclear / Needs Review",
      icon = icon("question-circle"),
      color = "yellow"
    )
  )

  output$hist_afinn <- renderPlotly({
    p <- filtered() %>%
      filter(!is.na(afinn_score)) %>%
      ggplot(aes(x = afinn_score, fill = source)) +
      geom_histogram(bins = 40, alpha = 0.7, position = "identity") +
      scale_fill_manual(values = c("SB2 Witness" = "#2C6E49",
                                   "HB3 Comment" = "#4A90D9")) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      labs(x = "AFINN Score", y = "Count", fill = NULL) +
      theme_minimal()
    ggplotly(p)
  })

  output$bar_bing_overall <- renderPlotly({
    p <- filtered_tokens() %>%
      inner_join(lex_bing, by = "word") %>%
      count(source, sentiment) %>%
      ggplot(aes(x = source, y = n, fill = sentiment)) +
      geom_col(position = "fill") +
      scale_fill_manual(values = c(positive = "#2C6E49", negative = "#C0392B")) +
      scale_y_continuous(labels = percent_format()) +
      labs(x = NULL, y = "Share of Sentiment Words", fill = NULL) +
      theme_minimal()
    ggplotly(p)
  })

  # ===== TAB 2: SENTIMENT BY STANCE ========================================

  output$bar_afinn_stance <- renderPlotly({
    df <- filtered() %>%
      filter(!is.na(afinn_score)) %>%
      group_by(source, stance) %>%
      summarise(mean_afinn = mean(afinn_score, na.rm = TRUE),
                se = sd(afinn_score, na.rm = TRUE) / sqrt(n()),
                .groups = "drop")
    p <- ggplot(df,
               aes(x = stance, y = mean_afinn, fill = source,
                   text = glue("Stance: {stance}\nSource: {source}\nMean: {round(mean_afinn,2)}"))) +
      geom_col(position = position_dodge(0.8), width = 0.7) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      scale_fill_manual(values = c("SB2 Witness" = "#2C6E49",
                                   "HB3 Comment" = "#4A90D9")) +
      labs(x = NULL, y = "Mean AFINN Score", fill = NULL) +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })

  output$box_bing_stance <- renderPlotly({
    p <- filtered() %>%
      filter(!is.na(bing_net)) %>%
      ggplot(aes(x = stance, y = bing_net, fill = stance)) +
      geom_boxplot(outlier.alpha = 0.3) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      scale_fill_manual(values = c(support = "#2C6E49",
                                   oppose  = "#C0392B",
                                   unclear = "#7F8C8D")) +
      labs(x = NULL, y = "Bing Net Score (pos − neg)", fill = NULL) +
      theme_minimal()
    ggplotly(p)
  })

  output$bar_top_words <- renderPlotly({
    df <- filtered_tokens() %>%
      filter(source == "HB3 Comment") %>%
      inner_join(lex_bing, by = "word") %>%
      count(stance, word, sentiment, sort = TRUE) %>%
      group_by(stance, sentiment) %>%
      slice_max(n, n = 8) %>%
      ungroup()
    p <- ggplot(df, aes(x = reorder_within(word, n, stance), y = n,
                        fill = sentiment)) +
      geom_col(show.legend = FALSE) +
      scale_x_reordered() +
      scale_fill_manual(values = c(positive = "#2C6E49", negative = "#C0392B")) +
      facet_wrap(~stance, scales = "free_y") +
      coord_flip() +
      labs(x = NULL, y = "Count") +
      theme_minimal(base_size = 11)
    ggplotly(p)
  })

  # ===== TAB 3: SENTIMENT BY CITY ==========================================

  output$bar_city_afinn <- renderPlotly({
    df <- city_afinn %>%
      arrange(mean_afinn) %>%
      slice(c(1:15, (nrow(.) - 14):nrow(.))) %>%
      mutate(dir = mean_afinn > 0)
    p <- ggplot(df,
               aes(x = reorder(city, mean_afinn), y = mean_afinn, fill = dir,
                   text = glue("{city}\nMean AFINN: {round(mean_afinn,2)}\nn = {n}"))) +
      geom_col() +
      scale_fill_manual(values = c("TRUE" = "#2C6E49", "FALSE" = "#C0392B"),
                        guide = "none") +
      geom_hline(yintercept = 0, linetype = "dashed") +
      coord_flip() +
      labs(x = NULL, y = "Mean AFINN Score") +
      theme_minimal(base_size = 12)
    ggplotly(p, tooltip = "text")
  })

  output$scatter_city_oppose <- renderPlotly({
    df <- city_stance %>%
      filter(stance == "oppose") %>%
      left_join(city_afinn %>% select(city, mean_afinn), by = "city") %>%
      mutate(label = glue("{city}\nOppose: {n} ({percent(pct,1)})\nMean AFINN: {round(mean_afinn,2)}"))
    plot_ly(df, x = ~pct, y = ~n, text = ~label, type = "scatter",
            mode = "markers",
            marker = list(color = ~mean_afinn, colorscale = "RdYlGn",
                          showscale = TRUE, size = 10, opacity = 0.8),
            hovertemplate = "%{text}<extra></extra>") %>%
      layout(xaxis = list(title = "Opposition Rate", tickformat = ".0%"),
             yaxis = list(title = "# Opposition Comments"))
  })

  # ===== TAB 4: NRC EMOTIONS ===============================================

  output$bar_nrc_compare <- renderPlotly({
    p <- filtered_tokens() %>%
      inner_join(lex_nrc, by = "word") %>%
      filter(!sentiment %in% c("positive", "negative"),
             stance %in% c("support", "oppose")) %>%
      count(stance, sentiment) %>%
      group_by(stance) %>%
      mutate(pct = n / sum(n)) %>%
      ungroup() %>%
      ggplot(aes(x = reorder(sentiment, pct), y = pct, fill = stance)) +
      geom_col(position = position_dodge(0.8), width = 0.7) +
      scale_fill_manual(values = c(support = "#2C6E49", oppose = "#C0392B")) +
      scale_y_continuous(labels = percent_format(accuracy = 1)) +
      coord_flip() +
      labs(x = NULL, y = "Share of Emotional Words", fill = "Stance") +
      theme_minimal()
    ggplotly(p)
  })

  output$pie_dominant_nrc <- renderPlotly({
    df <- filtered_tokens() %>%
      inner_join(lex_nrc, by = "word") %>%
      filter(!sentiment %in% c("positive", "negative")) %>%
      count(uid, sentiment) %>%
      group_by(uid) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      count(sentiment)
    plot_ly(df, labels = ~sentiment, values = ~n, type = "pie",
            textinfo = "label+percent") %>%
      layout(showlegend = FALSE)
  })

  # ===== TAB 5: ARGUMENT THEMES ============================================

  output$plot_themes <- renderPlotly({
    p <- ggplot(theme_freq,
               aes(x = theme, y = pct,
                   text = glue("{theme}\n{n} comments ({percent(pct,1)})"))) +
      geom_col(fill = "#1A3A5C") +
      scale_y_continuous(labels = percent_format()) +
      coord_flip() +
      labs(x = NULL, y = "Share of Opposition Comments") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })

  output$table_theme_desc <- renderTable({
    tibble(
      Theme            = names(themes),
      `Keywords include` = map_chr(themes, ~paste(head(., 4), collapse = ", ") %>%
                                     paste0("..."))
    )
  }, striped = TRUE, hover = TRUE, bordered = FALSE)

  output$plot_cooccurrence <- renderPlotly({
    comat <- oppose %>%
      select(all_of(theme_cols)) %>%
      rename_with(~str_remove(., "^theme_") %>%
                    str_replace_all("\\.", " ") %>% str_squish()) %>%
      { crossprod(as.matrix(.)) } %>%
      as.data.frame() %>%
      rownames_to_column("t1") %>%
      pivot_longer(-t1, names_to = "t2", values_to = "count") %>%
      filter(t1 != t2)

    plot_ly(comat, x = ~t2, y = ~t1, z = ~count, type = "heatmap",
            colorscale = list(c(0, "#f0f4f8"), c(1, "#1A3A5C"))) %>%
      layout(xaxis = list(tickangle = -35, title = ""),
             yaxis = list(title = ""),
             margin = list(b = 130, l = 200))
  })

  # ===== TAB 6: QUOTE BANK =================================================

  quotes_filtered <- reactive({
    df <- quote_bank
    if (input$quote_theme != "All")
      df <- df %>% filter(theme == input$quote_theme)
    df %>%
      filter(is.na(afinn_intensity) | afinn_intensity >= input$quote_intensity) %>%
      arrange(desc(afinn_intensity))
  })

  output$quote_cards <- renderUI({
    df <- quotes_filtered()
    if (nrow(df) == 0) return(p("No quotes match the current filters."))
    cards <- map(seq_len(min(nrow(df), 30)), function(i) {
      r <- df[i, ]
      div(class = "quote-card",
          p(r$quote_clean),
          div(class = "quote-meta",
              glue("— {r$speaker}, {r$location}  |  Theme: {r$theme}  |  Intensity: {round(r$afinn_intensity, 1)}")))
    })
    do.call(tagList, cards)
  })

  output$dl_quotes <- downloadHandler(
    filename = "hb3_opposition_quotes.csv",
    content  = function(file) write_csv(quotes_filtered(), file)
  )

  # ===== TAB 7: KEY PHRASES ================================================

  output$plot_bigrams <- renderPlotly({
    p <- tfidf_bigram %>%
      slice_max(tf_idf, n = 20) %>%
      ggplot(aes(x = reorder(bigram, tf_idf), y = tf_idf,
                 text = glue("{bigram}\nTF-IDF: {round(tf_idf,4)}\nCount: {n}"))) +
      geom_col(fill = "#C0392B") + coord_flip() +
      labs(x = NULL, y = "TF-IDF Score") + theme_minimal()
    ggplotly(p, tooltip = "text")
  })

  output$plot_trigrams <- renderPlotly({
    p <- tfidf_trigram %>%
      slice_max(tf_idf, n = 15) %>%
      ggplot(aes(x = reorder(trigram, tf_idf), y = tf_idf,
                 text = glue("{trigram}\nTF-IDF: {round(tf_idf,4)}\nCount: {n}"))) +
      geom_col(fill = "#8B0000") + coord_flip() +
      labs(x = NULL, y = "TF-IDF Score") + theme_minimal()
    ggplotly(p, tooltip = "text")
  })

  output$plot_unigrams <- renderPlotly({
    p <- tfidf_unigram %>%
      slice_max(tf_idf, n = 25) %>%
      ggplot(aes(x = reorder(word, tf_idf), y = tf_idf,
                 text = glue("{word}\nTF-IDF: {round(tf_idf,4)}\nCount: {n}"))) +
      geom_col(fill = "#E74C3C") + coord_flip() +
      labs(x = NULL, y = "TF-IDF Score") + theme_minimal()
    ggplotly(p, tooltip = "text")
  })

  # ===== TAB 8: TARGET CITIES ==============================================

  output$table_targets <- renderDT({
    top_targets %>%
      select(City = city, Oppose = oppose, Total = total,
             `Oppose %` = oppose_pct, Score = target_score,
             Priority = priority) %>%
      mutate(`Oppose %` = percent(`Oppose %`, 1),
             Score      = round(Score, 3)) %>%
      datatable(options = list(pageLength = 20, dom = "t", ordering = FALSE),
                rownames = FALSE, selection = "none") %>%
      formatStyle("Priority",
        backgroundColor = styleEqual(
          c("Tier 1 — Mobilize", "Tier 2 — Persuade", "Tier 3 — Monitor"),
          c("#1A3A5C", "#4A90D9", "#A8C8E8")),
        color = styleEqual(
          c("Tier 1 — Mobilize", "Tier 2 — Persuade", "Tier 3 — Monitor"),
          c("white", "white", "#333")))
  })

  output$map_targets <- renderLeaflet({
    map_data <- city_geo %>%
      select(city, lon, lat) %>%
      filter(!is.na(lon), !is.na(lat)) %>%
      inner_join(top_targets, by = "city")
    pal <- colorFactor(c("#1A3A5C","#4A90D9","#A8C8E8"),
                       levels = c("Tier 1 — Mobilize","Tier 2 — Persuade","Tier 3 — Monitor"))
    leaflet(map_data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(lng=~lon, lat=~lat, radius=~log(oppose+1)*5,
                       color=~pal(priority), fillOpacity=0.85,
                       popup=~glue("<b>{city}</b><br>Priority: {priority}<br>
                     Oppose: {oppose} ({percent(oppose_pct,1)})<br>
                     Score: {round(target_score,3)}")) %>%
      addLegend("bottomright", pal=pal, values=~priority,
                title="Campaign Tier", opacity=1)
  })
  
  output$plot_geo_scatter <- renderPlotly({
    df <- city_targeting %>%
      filter(!is.na(mean_intensity), total >= 10) %>%
      mutate(label = glue("{city}\nOppose: {oppose} ({percent(oppose_pct,1)})\nIntensity: {round(mean_intensity,1)}"))
    plot_ly(df, x = ~oppose_pct, y = ~oppose, size = ~mean_intensity,
            text = ~label, type = "scatter", mode = "markers",
            marker = list(color = ~target_score,
                          colorscale = list(c(0,"#A8C8E8"), c(1,"#1A3A5C")),
                          showscale = TRUE, colorbar = list(title = "Score"),
                          sizemode = "area", opacity = 0.75),
            hovertemplate = "%{text}<extra></extra>") %>%
      layout(xaxis = list(title = "Opposition Rate", tickformat = ".0%"),
             yaxis = list(title = "# Opposition Comments"),
             showlegend = FALSE)
  })

  # ===== TAB 9: DATA EXPLORER ==============================================

  output$table_scored <- renderDT({
    filtered() %>%
      select(source, name, stance, city, state,
             afinn_score, afinn_per100, bing_net, bing_pct_pos) %>%
      datatable(filter  = "top",
                options = list(pageLength = 20, scrollX = TRUE),
                rownames = FALSE) %>%
      formatRound(c("afinn_score","afinn_per100","bing_net","bing_pct_pos"),
                  digits = 2)
  })

} # end server

shinyApp(ui = ui, server = server)

