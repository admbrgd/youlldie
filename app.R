# This is a Shiny web application named "youlldie" that runs a model for statistically predicting 
# one's cause and age of death based on one's inherited risk factors and lifestyle choices.

# How the model works:

# 1. LIFE TABLE. The starting point is the official chance of dying at each age, for the
# person's country and sex (CDC for the United States, United Nations for other countries).

# 2. CAUSES. That chance is split between the most common causes of death, using the CDC's
# deaths by cause and age, plus "All other causes".

# 3. PERSONAL RISK. Each cause is raised or lowered by the person's answers. The multipliers
# are in factors.csv (answers) and factors_cont.csv (sliders). 1 = the average adult, >1 =
# detrimental, <1 = beneficial. A question that isn't answered counts as average.

# 4. SURVIVAL. The model follows the person year by year from their current age, which gives
# the predicted lifespan, the chance of dying from each cause and the average age at which
# that happens. The chances of all causes (without double counting) add up to 100 %.

# The bubble plot shows the AGE of death on the x-axis and the PROBABILITY on the y-axis. The
# size of the bubbles is the number of deaths from that cause per year in the United States.

# The result is a statistical estimate for people with similar answers, not a medical
# prediction for one person.

# Packages ---------------------------------------------------------------------
# load required packages:
library(shiny)
library(gridExtra)
library(ggrepel)
library(plotly)
library(ggplot2)
library(dplyr)
library(tidyr)
library(bslib)

# DATA -------------------------------------------------------------------------
# All the numbers the model uses are in six CSV files, in the same folder as this script:
#  * cdc_life_table_us_2024.csv            chance of dying at each age, United States (CDC)
#  * un_life_tables_countries_2023.csv     death rate at each age, every other country (UN)
#  * cdc_deaths_by_cause_and_age_2023.csv  US deaths by cause and age group (CDC)
#  * factors.csv                           effect of each answer (sex, race, BMI, ...)
#  * factors_cont.csv                      effect of each slider (drinks, smokes, exercise)
#  * race_by_country.csv                   effect of race, for countries other than the US
# To update the model with a newer year, replace the file; the code doesn't change.
read_data <- function(file) as.data.frame(readr::read_csv(file, show_col_types = FALSE))
cdc_life     <- read_data("cdc_life_table_us_2024.csv")
un_life      <- read_data("un_life_tables_countries_2023.csv")
deaths       <- read_data("cdc_deaths_by_cause_and_age_2023.csv")
factors      <- read_data("factors.csv")
factors_cont <- read_data("factors_cont.csv")
race_effects <- read_data("race_by_country.csv")

US <- "United States"
COUNTRY_REGION <- c(setNames("North America", US), tapply(un_life$region, un_life$country, `[`, 1))
COUNTRIES <- unique(un_life$country)
COUNTRIES <- append(COUNTRIES, US, after = match("United Kingdom", COUNTRIES))

# Stroke and Coronary Heart Diseases are part of Cardiovascular Diseases. They are listed on
# their own as well, but left out of totals so that nobody is counted twice.
CVD_PARTS <- c("Coronary Heart Diseases", "Stroke")
OTHER     <- "All other causes"
CAUSES    <- c(setdiff(unique(factors$cause), OTHER), OTHER)

# SURVIVAL MODEL ---------------------------------------------------------------
# 1. Take the death rate at every age for the person's country and sex (life table).
# 2. Split it between the causes of death (CDC), plus "All other causes".
# 3. Raise or lower each cause according to the person's answers (factors files).
# 4. Follow the person year by year from their current age. This gives the chance of dying
#    at each age, and so the predicted lifespan, the chance of dying from each cause and the
#    average age at which that happens.
AGES <- 0:119

# death rate at ages 0-119. The tables stop at 99 or 100; older ages continue at +5 % a year.
extend_rates <- function(m) {
  n <- length(m)
  pmin(c(m, m[n] * 1.05^seq_len(length(AGES) - n)), 1.5)
}
RATES <- c(
  setNames(list(lapply(c(Male = "qx_male", Female = "qx_female", Both = "qx_both"),
                       function(col) extend_rates(-log(1 - cdc_life[[col]])))), US),
  lapply(split(un_life, un_life$country), function(d) {
    d <- d[order(d$age), ]
    list(Male = extend_rates(d$mx_male), Female = extend_rates(d$mx_female),
         Both = extend_rates(d$mx_both))
  })
)

# share of all deaths due to each cause, at each age (rows = ages, columns = causes)
CAUSE_SHARE <- local({
  counts <- tapply(deaths$deaths, list(deaths$age_from, deaths$cause), sum)
  counts <- counts / counts[, "All causes"]
  # between the middles of the CDC's 10-year age groups, move gradually from one to the next
  from <- as.numeric(rownames(counts))
  mid  <- c(0, 2.5, 10, 20, 30, 40, 50, 60, 70, 80, 90)[seq_along(from)]
  sapply(setdiff(CAUSES, OTHER), function(cause) approx(mid, counts[, cause], AGES, rule = 2)$y)
})

# How strongly the answers count at each age: not for children, fully from 18 to 75, then
# gradually less (70 % from age 100). Studies find smaller relative risks at older ages.
AGE_WEIGHT <- ifelse(AGES < 18, 0, approx(c(0, 75, 100, 119), c(1, 1, 0.7, 0.7), AGES)$y)

# Risks are multiplied together, but real-life risk factors overlap (e.g. low income and
# smoking), so very large or very small combined effects are toned down.
OVERLAP <- 3
tone_down <- function(log_risk) OVERLAP * tanh(log_risk / OVERLAP)

# Multipliers as a table (rows = causes, columns = answers), to look them up quickly
as_lookup <- function(f) {
  key <- paste(f$var, f$value, sep = "|")
  m <- matrix(1, length(CAUSES), length(unique(key)), dimnames = list(CAUSES, unique(key)))
  m[cbind(f$cause, key)] <- f$multiplier
  m
}
RISK <- as_lookup(factors[factors$category == "risk", ])   # changes how likely a cause is
MIX  <- as_lookup(factors[factors$category == "mix", ])    # only changes the mix of causes
RISK_VARS <- unique(factors$var[factors$category == "risk"])

answer <- function(inp, id) {
  x <- inp[[id]]
  if (length(x) != 1 || is.na(x) || !nzchar(as.character(x))) NULL else as.character(x)
}

# Combined effect of all the answers on each cause (1 = same as the average American adult)
personal_risk <- function(inp, country) {
  log_risk <- setNames(numeric(length(CAUSES)), CAUSES)
  if (nothing_entered(inp)) return(exp(log_risk))
  for (v in setdiff(RISK_VARS, "race")) {
    key <- paste(v, answer(inp, v), sep = "|")
    if (!is.null(answer(inp, v)) && key %in% colnames(RISK)) log_risk <- log_risk + log(RISK[, key])
  }
  for (v in unique(factors_cont$var)) {
    x <- answer(inp, v)
    if (is.null(x)) next
    f <- factors_cont[factors_cont$var == v, ]
    f <- f[match(CAUSES, f$cause), ]
    log_risk <- log_risk + log((1 + f$coefficient * as.numeric(x)^f$power) /
                               (1 + f$coefficient * f$population_mean))
  }
  exp(tone_down(log_risk))
}

# RACE. Differences between groups depend on the country, so each country has its own figures:
# the US (by cause, in factors.csv) and the countries in race_by_country.csv. Elsewhere, or
# for a group without figures, the answer has no effect (NULL).
# Where a group lives shorter lives, part of the gap comes from income, education and living
# situation. If the person has answered those, that part is taken out, so that it isn't
# counted twice. Shares of the gap: Bundy et al., Lancet Public Health 2023 (Black and White
# adults in the US; used for the other groups and countries as the best available figure).
RACE_GAP_EXPLAINED <- c(inc = 0.236, edu = 0.106, liv = 0.181)
race_risk <- function(inp, country) {
  race <- answer(inp, "race")
  if (is.null(race)) return(NULL)
  if (country == US) {
    log_risk <- log(RISK[, paste0("race|", race)])
  } else {
    m <- race_effects$multiplier[race_effects$country == country & race_effects$race == race]
    if (length(m) == 0) return(NULL)
    log_risk <- setNames(rep(log(m[1]), length(CAUSES)), CAUSES)
  }
  answered <- !vapply(names(RACE_GAP_EXPLAINED), function(id) is.null(answer(inp, id)), logical(1))
  if (mean(log_risk) > 0) log_risk <- log_risk * (1 - sum(RACE_GAP_EXPLAINED[answered]))
  exp(log_risk)
}

# Runs the model. `inp` is Shiny's `input` or a plain list with the same names. Returns:
#  lifespan  predicted age at death
#  sd        standard deviation of the age at death: how much people like this differ
#  curve     chance (%) of having died by each age, drawn over the bubble chart
#  causes    for each cause: probability (%), average age at death and relative risk
run_model <- function(inp) {
  country <- answer(inp, "cty")
  if (is.null(country) || !country %in% names(RATES)) country <- US
  sex <- answer(inp, "sex")
  if (is.null(sex)) sex <- "Both"
  age_now <- if (is.null(answer(inp, "cage"))) 0 else as.numeric(answer(inp, "cage"))
  
  # step 1: life table
  total <- RATES[[country]][[sex]]
  # step 2: split between causes
  mix <- setNames(rep(1, length(CAUSES)), CAUSES)
  if (sex != "Both") mix <- mix * MIX[, paste0("sex|", sex)]
  if (country != US) mix <- mix * MIX[, paste0("region|", COUNTRY_REGION[[country]])]
  share <- sweep(CAUSE_SHARE, 2, mix[colnames(CAUSE_SHARE)], `*`)
  # the sex factors compare men or women with everyone, so take out the overall difference,
  # which is already in the life table
  share <- share * RATES[[country]][["Both"]] / total
  in_total <- setdiff(colnames(share), CVD_PARTS)
  share <- share * pmin(1, 0.97 / rowSums(share[, in_total]))
  share <- cbind(share, 1 - rowSums(share[, in_total]))
  colnames(share)[ncol(share)] <- OTHER
  # Cardiovascular = coronary + stroke + the rest, so that each part keeps its own risks
  cvd <- "Cardiovascular Diseases"
  share[, cvd] <- pmax(share[, cvd] - rowSums(share[, CVD_PARTS]), 0)
  # step 3: personal risks
  risk <- personal_risk(inp, country)
  hazard <- share[, CAUSES] * total * exp(outer(AGE_WEIGHT, log(risk)))
  race <- race_risk(inp, country)
  if (!is.null(race)) {
    hazard <- hazard * exp(outer(pmax(AGE_WEIGHT, AGES < 18), log(race)))
  }
  # step 4: follow the person year by year
  hazard <- hazard[AGES >= age_now, , drop = FALSE]
  ages   <- AGES[AGES >= age_now]
  yearly <- rowSums(hazard)
  alive  <- c(1, exp(-cumsum(yearly)))[seq_along(ages)]
  dying  <- alive * (1 - exp(-yearly))
  dying[length(dying)] <- alive[length(alive)]
  mid    <- ages + ifelse(ages == 0, 0.1, 0.5)
  by_cause <- hazard / yearly * dying
  by_cause[, cvd] <- rowSums(by_cause[, c(cvd, CVD_PARTS)])
  
  prob <- colSums(by_cause)
  # relative risk of the whole cardiovascular group = its parts weighted by CDC deaths
  if_avg <- tapply(deaths$deaths, deaths$cause, sum)
  w <- c(if_avg[[cvd]] - sum(if_avg[CVD_PARTS]), if_avg[CVD_PARTS])
  risk[cvd] <- sum(w * risk[c(cvd, CVD_PARTS)]) / sum(w)
  cum <- cumsum(dying)
  list(
    lifespan = sum(dying * mid),
    sd       = sqrt(sum(dying * (mid - sum(dying * mid))^2)),
    curve    = data.frame(age = c(age_now, ages + 1), died = c(0, pmin(cum, 1)) * 100),
    country  = country,
    causes   = data.frame(cause = CAUSES, age = colSums(by_cause * mid) / prob,
                          probability = prob * 100, risk = unname(risk[CAUSES]),
                          pop = unname(ifelse(CAUSES %in% names(if_avg), if_avg[CAUSES], NA)))
  )
}

# UI ---------------------------------------------------------------------------
# the following section is to build a ui object that lays out a webpage (html) for the app (it converts R -> html)

# LAYOUT UPDATE: overview of the responsive layout ------------------------------
#  * Sidebar: 360 px wide. Open on desktop; on phones it starts closed so people land on
#    the results, and a labelled button opens the form (open = "desktop").
#  * Main panel: three cards (results | chart | "What if"). Results and chart sit side by
#    side from 1200 px up and stack below that; "What if" always spans the full width.
#  * Sidebar form: Yes/No questions are one line each; Sex runs inline.
#  * Chart: redrawn in a phone-friendly way when its container is narrow (see server).

# A compact "Yes / No" question: the question on the left and the two answers on the
# right, on one line. Same input ids, labels and choices as before, so the model code
# is untouched; it just takes about half the vertical space in the sidebar.
yes_no <- function(id, label) {
  tags$div(class = "yn-row",
    radioButtons(inputId = id, label = label, choices = list("Yes", "No"),
      selected = character(0), inline = TRUE))
}

# Page styles. Kept here (instead of a www/ folder) so the app stays a single script.
app_css <- r"---(
/* ---------- Sidebar form ---------- */
/* Inline radio groups (Sex, Yes/No): even spacing, wrapping to a second line if needed. */
.sidebar .shiny-input-container-inline .shiny-options-group {
  display: flex;
  flex-wrap: wrap;
  column-gap: 1rem;
  row-gap: 0.1rem;
}
.sidebar .radio-inline { margin: 0; }
/* Yes/No questions: question on the left, the two answers on the right. */
.yn-row .shiny-input-radiogroup {
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: 0.75rem;
  margin-bottom: 0.45rem;
}
.yn-row .shiny-input-radiogroup > .control-label { margin: 0; flex: 1 1 auto; }
.sidebar .yn-row .shiny-options-group { flex: 0 0 auto; flex-wrap: nowrap; }

/* Country list: a comfortable height, and rows that are easy to tap. */
.selectize-dropdown { z-index: 2000; }
.selectize-dropdown .selectize-dropdown-content { max-height: min(50vh, 380px); -webkit-overflow-scrolling: touch; }
.selectize-dropdown .option { padding: 0.45rem 0.75rem; }

/* ---------- Results card ---------- */
/* "73 years ± 12": one size and colour, with the same space on both sides of the ± sign. */
.lifespan {
  display: flex; flex-wrap: wrap; justify-content: center; align-items: baseline; column-gap: 0.75rem;
  padding: 0.25rem 0 0.75rem;
  font-size: 2.5rem; font-weight: 700; line-height: 1.15; color: var(--bs-primary, #265070);
}
/* The standard deviation is slightly more transparent than the lifespan. */
.lifespan-sd { display: inline-flex; align-items: baseline; column-gap: 0.75rem; opacity: 0.65; }
/* The sign is lifted to sit halfway up the numbers. */
.lifespan-pm { font-size: 2rem; font-weight: 600; position: relative; top: -0.12em; }

/* ---------- Card headers ---------- */
.card > .card-header { background-color: var(--header-color); }
.card.whatif-card > .card-header { background-color: var(--header-whatif-color); }
/* One row per cause: the percentage in its own column so the numbers line up, and a
   sentence that wraps hangs under the text rather than under the number. */
.result-row {
  display: grid;
  grid-template-columns: 4.6rem 1fr;
  column-gap: 0.6rem;
  align-items: baseline;
  padding: 0.3rem 0;
  line-height: 1.4;
  border-bottom: 1px solid rgba(0, 0, 0, 0.08);
}
.result-row:last-child { border-bottom: 0; }
.result-prob { text-align: right; white-space: nowrap; }

/* ---------- Chart card ---------- */
/* As tall as the screen allows (but not huge), never squashed. */
#bubble { height: min(75vh, 620px) !important; min-height: 380px; }
/* From 1200 px up the chart sits beside the results and stays in view while the longer
   results list scrolls. (The second grid item is the chart card.) */
@media (min-width: 1200px) {
  .results-grid > .bslib-grid-item:nth-child(2) {
    position: sticky;
    top: 0;
    align-self: start;
  }
}
/* Same space between the results/chart row and the "What if" card in every bslib version. */
.main .results-grid { margin-bottom: var(--bslib-spacer, 1rem); }

/* ---------- What if card ---------- */
.whatif-list { padding-left: 1.1rem; margin-bottom: 0; }
.whatif-list li + li { margin-top: 0.6rem; }

/* ---------- Tablets (576-991 px): a narrower sidebar leaves room for the results ---------- */
@media (min-width: 576px) and (max-width: 991.98px) {
  .bslib-sidebar-layout {
    --_sidebar-width: 300px !important;        /* bslib 0.6 and newer */
    --bslib-sidebar-width: 300px !important;   /* bslib 0.5.x */
  }
}

/* ---------- Phones (below 576 px) ---------- */
@media (max-width: 575.98px) {
  .result-row { grid-template-columns: 3.8rem 1fr; font-size: 0.9rem; line-height: 1.35; }
  #bubble { height: 420px !important; min-height: 0; }
  /* The sidebar toggle becomes a labelled button so people can find the form. */
  .bslib-sidebar-layout > button.collapse-toggle,
  .bslib-sidebar-layout > button.collapse-toggle:hover,   /* a tap leaves the button "hovered" on a phone */
  .bslib-sidebar-layout > button.collapse-toggle:focus {
    width: auto;
    height: 2rem !important;   /* bslib 0.5.x sizes the button from its small icon only */
    padding: 0 0.9rem 0 0.6rem;
    gap: 0.4rem;
    font-size: 0.875rem;
    font-weight: 600;
    line-height: 1;
    white-space: nowrap;
    background-color: var(--bs-primary, #355E58);
    border: none;
    border-radius: 2rem;
    color: #fff !important;     /* bslib makes it dark while the form is closed */
  }
  .bslib-sidebar-layout > button.collapse-toggle::after { content: "Enter your information"; }
  .bslib-sidebar-layout > button.collapse-toggle[aria-expanded="true"]::after { content: "See your results"; }
  /* bslib 0.5.x lays the button on top of the main panel (newer versions give it its own row),
     so move it down a little and leave room for it above the first card. */
  .bslib-sidebar-layout[data-bslib-sidebar-open] > button.collapse-toggle { top: 0.5rem !important; }
  .bslib-sidebar-layout[data-bslib-sidebar-open] > .main { padding-top: 3.5rem; }
  /* bslib 0.6.x: the same, when the form is closed (newer versions have data-open-mobile) */
  .bslib-sidebar-layout.sidebar-collapsed:not([data-open-mobile]) > .main { padding: 3.5rem 1rem 1rem !important; }
  /* bslib 0.5.x: let the form use more of the screen when it is open */
  .bslib-sidebar-layout { --bslib-sidebar-max-height-mobile: 70vh !important; }
}
)---"

# COLOURS ----------------------------------------------------------------------
# CHOOSE THE PALETTE HERE: "current", "original", "cafe", "dopely", "harbour", "science" or "focus"
PALETTE <- "focus"

# Thin outline around the bubbles: TRUE or FALSE
BUBBLE_BORDER <- FALSE

# How solid the bubbles are: 0 = invisible, 1 = solid. Lower values show overlaps better.
BUBBLE_OPACITY <- 0.4

# app = sliders, buttons and the big number; lifespan = dashed line and years ahead in the life bar;
# gain = years gained with healthier choices; rest = rest of the life bar; curve = chance of dying
# before each age (curve_text = its label). bubbles = NULL gives each cause its own viridis colour.
PALETTES <- list(
  # Teal and coral (version 9)
  current = list(
    app = "#355E58", lifespan = "#355E58", gain = "#72B0AB", rest = "#FFEDD1",
    curve = "#B89D47", curve_text = "#7A6726",
    bubbles = c(heart = "#72B0AB", heart2 = "#BCDDDC", cancer = "#FE9179", lungs = "#B89D47", metabolic = "#CFB97E", brain = "#FFEDD1", external = "#FDC1B4")),
  # The original bubble colours (viridis)
  original = list(
    app = "#31688E", lifespan = "#31688E", gain = "#FDE725", rest = "#E9ECEF",
    curve = "#23888E", curve_text = "#1A6B70",
    bubbles = NULL),
  # Colours Cafe: brown, mauve, green
  cafe = list(
    app = "#764C46", lifespan = "#764C46", gain = "#4A8678", rest = "#DDDDE6",
    curve = "#4A8678", curve_text = "#3A6B60",
    bubbles = c(heart = "#4A8678", heart2 = "#B6C1CE", cancer = "#B497AB", lungs = "#764C46", metabolic = "#C9B0AB", brain = "#DDDDE6", external = "#DCCAD6")),
  # Dopely: deep teal and orange
  dopely = list(
    app = "#027184", lifespan = "#004A59", gain = "#0193A5", rest = "#FDE9DD",
    curve = "#C73618", curve_text = "#C73618",
    bubbles = c(heart = "#0193A5", heart2 = "#99D4DB", cancer = "#F16744", lungs = "#F6A278", metabolic = "#027184", brain = "#FAD0BB", external = "#C73618")),
  # Suggestion: the icon's blue, lighter, with amber
  harbour = list(
    app = "#1F5673", lifespan = "#1F5673", gain = "#F2B84B", rest = "#E6EDF1",
    curve = "#D98E04", curve_text = "#8A5A00",
    bubbles = c(heart = "#5B93B3", heart2 = "#B5D0DF", cancer = "#E9A23B", lungs = "#8FA9A0", metabolic = "#C9BFA8", brain = "#D9DEE3", external = "#E58B74")),
  # Suggestion: Paul Tol's 'light' scheme, made for scientific charts
  science = list(
    app = "#225555", lifespan = "#225555", gain = "#44BB99", rest = "#EEEEEE",
    curve = "#882255", curve_text = "#882255",
    bubbles = c(heart = "#77AADD", heart2 = "#99DDFF", cancer = "#EE8866", lungs = "#BBCC33", metabolic = "#EEDD88", brain = "#DDDDDD", external = "#FFAABB")),
  # Focus: blues made from the icon's dark blue (#0e3851), one accent for the lifespan. The bubble
  # colours are deep because BUBBLE_OPACITY lightens them.
  focus = list(
    app = "#265070", lifespan = "#D1452B", gain = "#F7B59F", rest = "#E6EDF2",
    header = "#C2D6E1",
    curve = "#5E8199", curve_text = "#44687F",
    bubbles = c(heart = "#1F5C82", heart2 = "#4C87A9", cancer = "#2F759D", lungs = "#2B6489",
                metabolic = "#3B7391", brain = "#6699B5", external = "#4C87A9"))
)
COLORS <- PALETTES[[PALETTE]]
if (is.null(COLORS)) stop("PALETTE must be one of: ", paste(names(PALETTES), collapse = ", "))

# Related causes share a bubble colour
CAUSE_GROUPS <- c(
  "Cardiovascular Diseases" = "heart", "Coronary Heart Diseases" = "heart2", "Stroke" = "heart2",
  "Cancer" = "cancer",
  "Chronic Lower Respiratory Diseases" = "lungs", "Influenza and Pneumonia" = "lungs",
  "COVID-19" = "lungs", "Septicemia" = "lungs",
  "Diabetes" = "metabolic", "Kidney Diseases" = "metabolic", "Liver Diseases" = "metabolic",
  "Alzheimer’s Disease" = "brain",
  "Drug Overdose" = "external", "Motor Vehicle Accident" = "external", "Fall" = "external",
  "Suicide" = "external"
)
bubble_scale <- if (is.null(COLORS$bubbles)) scale_color_viridis_d(guide = "none") else
  scale_color_manual(values = setNames(COLORS$bubbles[CAUSE_GROUPS], names(CAUSE_GROUPS)), guide = "none")

# Card headers: the light blue of the palest bubbles (for the other palettes, a light tint of the
# app's colour), and the colour of the years gained for the "What if" card.
HEADER_COLOR <- if (is.null(COLORS$header)) colorRampPalette(c("#FFFFFF", COLORS$app))(101)[26] else COLORS$header
header_css <- paste0(":root { --header-color: ", HEADER_COLOR, "; --header-whatif-color: ", COLORS$gain, "; }")

ui <- page_sidebar(
#  title = "YOU'LL DIE",
  # UPDATED: page_sidebar() is "fillable" by default, which squeezes every main-panel
  # element into the height of the browser window. A section added below the chart
  # then gets little or no height and looks like it isn't there. With fillable = FALSE
  # the main panel is a normal page that scrolls, so the "What if" card is fully visible.
  fillable = FALSE,
  theme = bs_theme(primary = COLORS$app),
  # LAYOUT UPDATE: page styles (app_css, defined above)
  tags$head(tags$style(HTML(app_css)), tags$style(HTML(header_css))),
  ## Risk Factors ----------------------------------------------------------------
  # The following section is to add input functions corresponding to Risk Factors (e.g.: Sex, Race, # of drinks/week, etc.) 
  # Individual Risk Factors are grouped by Domain (e.g.: DEMOGRAPHICS, SOCIAL STATUS, etc.)
  
  # LAYOUT UPDATE: width 400 -> 360 gives the results more room on laptops.
  # open = "desktop": open on desktop, closed on phones (it was "open" on both).
  sidebar = sidebar(width = 360, open = "desktop",
    # UPDATED: LIFESTYLE is the first panel, and the one that is open when the app starts.
    accordion(style = "--bs-accordion-bg: unset;", multiple = FALSE, open = "LIFESTYLE",
      ### LIFESTYLE ------------------------------------------------------------------
      accordion_panel(
        "LIFESTYLE",
        
        #### Weekly Drinks ----
        
        sliderInput(inputId="drk",
          label="Number of drinks per week",
          value=0, min=0, max=20),
        
        #### Weekly Smokes ----
        
        sliderInput(inputId="smk",
          label="Number of smokes per week",
          value=0, min=0, max=140),
        
        #### Number of moderate intensity physical activity minutes per week ----
        
        sliderInput(inputId="mpa",
          label="Number of minutes of moderate intensity physical activity per week",
          value=0, min=0, max=300),
        
        #### Number of high intensity physical activity minutes per week ----
        
        sliderInput(inputId="hpa",
          label="Number of minutes of vigorous intensity physical activity per week",
          value=0, min=0, max=100),
        
        #### Number of Hours of Sleep per Day ----
        
        sliderInput(inputId="hsd",
          label="Number of hours of sleep per day",
          value=7, min=0, max=24),
        
      ),
      ### DEMOGRAPHICS ---------------------------------------------------------------
      accordion_panel(
        "DEMOGRAPHICS",
        
        #### Current Age ----
        
        sliderInput(inputId="cage",
          label="Age",
          value=0, min=0, max=100),
        
        #### Sex ----
        
        radioButtons(inputId="sex", label="Sex", inline=TRUE, choices=list("Male",
          "Female"), 
          selected=character(0)),
        
        #### Country ----
        # A searchable list: scroll it, or type the first letters. dropdownParent = "body"
        # lets the list open over the page instead of being cut off by the sidebar.
        
        selectizeInput(inputId="cty", label="Country", width="100%",
          choices=c("Type or scroll to find your country"="", COUNTRIES),
          options=list(maxOptions=500, dropdownParent="body")),
        
        #### Race ----
        # The effect depends on the country (see race_risk()); the note below says when there
        # are no figures.
        
        radioButtons(inputId="race", label="Race", choices=list("White",
          "Black",
          "Asian",
          "Indigenous",
          "Other"), 
          selected=character(0)),
        uiOutput("race_note"),
        
      ),
      ### SOCIAL STATUS --------------------------------------------------------------
      accordion_panel(
        "SOCIAL STATUS",
        
        #### Income Group ----
        
        radioButtons(inputId="inc", label="Income Group", choices=list("Poor",
          "Lower-middle",
          "Middle",
          "Upper-middle",
          "Rich"),
          selected=character(0)),
        
        #### Living Situation ----
        
        radioButtons(inputId="liv", label="Living Situation",
          choices=c("Living with a spouse or partner" = "Living with a spouse or partner",
            "Single, living with others (family, friends, roommates)" = "Single, living with others",
            "Single, living alone" = "Single, living alone"),
          selected=character(0)),
        
        #### Education ----
        
        radioButtons(inputId="edu", label="Education", choices=list("No Formal Schooling",
          "Primary Education (Elementary School)",
          "Secondary Education (High School)",
          "Tertiary Education (Bachelor's degree, Professional, Occupational, Technical or Vocational program",
          "Master's degree",
          "Doctoral degree"),
          selected=character(0)),
      ),
      ### VITALS ---------------------------------------------------------------------
      accordion_panel(
        "VITALS",
        
        #### Systolic Blood Pressure (mm/Hg) ----
        
        radioButtons(inputId="sys", label="Blood Pressure", choices=list("Normal (SBP <120 mmHG)",
          "Elevated (SBP 120-129 mmHG)",
          "High Blood Pressure Stage 1 (SBP 130-140 mmHG)",
          "High Blood Pressure Stage 2 (SBP >140 mmHG)"),
          selected=character(0)),
        
        #### Body Mass Index ----
        
        radioButtons(inputId="bmi", label="Body Mass Index", choices=list("Underweight (<18.5)",
          "Normal Weight (18.5-24.9)",
          "Overweight (25-29.9)",
          "Obese (>30)"),
          selected=character(0)),
      ),
      ### MEDICAL HISTORY ------------------------------------------------------------
      accordion_panel(
        "MEDICAL HISTORY",
        tags$p("Are you currently living with the following conditions?"),
        
        #### High Blood Cholesterol ----
        
        yes_no("hbc", "High Blood Cholesterol"),
        
        #### Cardiovascular Disease (CVD) ----
        
        yes_no("cvd", "Cardiovascular Disease"),
        
        #### Chronic Obstructive Pulmonary Disease (COPD) ----
        
        yes_no("copd", "Chronic Obstructive Pulmonary Disease"),
        
        #### Diabetes ----
        
        yes_no("dia", "Diabetes"),
        
        #### Depression ----
        
        yes_no("dep", "Depression"),
        
        #### Cancer ----
        
        yes_no("can", "Cancer"),
        
        #### Alzheimer ----
        
        yes_no("alz", "Alzheimer"),
      ),
      ### FAMILY HISTORY ===---------------------------------------------------------
      accordion_panel(
        "FAMILY HISTORY",
        tags$p("Has someone in your family (Father, Mother, Brother, Sister experienced the following conditions?"),
        
        #### Family History of Cardiovascular Disease (CVD) ----
        
        yes_no("fcvd", "Family History of Cardiovascular Disease"),
        
        #### Family History of Chronic Obstructive Pulmonary Disease (COPD) ----
        
        yes_no("fcopd", "Family History of Chronic Obstructive Pulmonary Disease"),
        
        #### Family History of Diabetes ----
        
        yes_no("fdia", "Family History of Diabetes"),
        
        #### Family History of Depression ----
        
        yes_no("fdep", "Family History of Depression"),
        
        #### Family History of Cancer ----
        
        yes_no("fcan", "Family History of Cancer"),
        
        #### Family History of Alzheimer ----
        
        yes_no("falz", "Family History of Alzheimer")
      )
    )
  ),
  
  ## Main Panel -------------------------------------------------------------------
  # The following section is to indicate what to display on the mainPanel

  # LAYOUT UPDATE: the main panel is three cards. "Results" and "chart" sit side by side
  # on wide screens (xl = 1200 px and up) and stack (results first) below that, including
  # on phones. "What if" always spans the full width underneath.
  layout_columns(
    col_widths = breakpoints(sm = 12, xl = c(5, 7)),
    class = "results-grid",

    card(
      card_header(tags$strong(textOutput("lifespan_title", inline = TRUE))),
      # (one wrapper div around the rows: card_body() puts a gap between its direct children)
      card_body(
        uiOutput("lifespan"),
        tags$strong("Based on the information entered, statistically, you have:"),
        tags$div(class = "results-list",
          lapply(seq_along(CAUSES), function(i) {
            tags$div(class = "result-row",
              tags$strong(class = "result-prob", textOutput(paste0("textprob", i), inline = TRUE), "%"),
              tags$span(
                "chance of dying from", tags$strong(textOutput(paste0("textcause", i), inline = TRUE)),
                "at the age of", tags$strong(textOutput(paste0("textage", i), inline = TRUE))
              )
            )
          })
        )
      )
    ),

    ## Plot Window Fitting ----
    # Here are parameters related to the bubble-plot's window fitting

    card(
      card_header(tags$strong("Probability and age of death by cause")),
      card_body(plotlyOutput("bubble", height = "560px"))
    )
  ),

  ## What if ----------------------------------------------------------------------
  # NEW: "What if" section, shown as a full-width card under the text and the bubble chart.
  # It is a direct child of page_sidebar() (not inside layout_columns()), so it always
  # spans the main panel. Its content is built on the server by output$whatif.
  card(
    class = "whatif-card",
    card_header(tags$strong("What if you changed your lifestyle?")),
    card_body(uiOutput("whatif"))
  ),

)

# WHAT IF HELPERS ---------------------------------------------------------------
# NEW: everything in this section supports the "What if" card.

# NEW: healthy answers for the radio buttons. These must match the UI choices exactly.
HEALTHY_BMI <- "Normal Weight (18.5-24.9)"
HEALTHY_SYS <- "Normal (SBP <120 mmHG)"

# NEW: how each cause is written inside a sentence.
WHATIF_NAMES <- c(
  "Cardiovascular Diseases"            = "cardiovascular diseases",
  "Coronary Heart Diseases"            = "coronary heart diseases",
  "Stroke"                             = "stroke",
  "Cancer"                             = "cancer",
  "COVID-19"                           = "COVID-19",
  "Alzheimer’s Disease"                = "Alzheimer’s disease",
  "Chronic Lower Respiratory Diseases" = "chronic lower respiratory diseases",
  "Diabetes"                           = "diabetes",
  "Drug Overdose"                      = "a drug overdose",
  "Motor Vehicle Accident"             = "a motor vehicle accident",
  "Fall"                               = "a fall",
  "Influenza and Pneumonia"            = "influenza and pneumonia",
  "Kidney Diseases"                    = "kidney diseases",
  "Suicide"                            = "suicide",
  "Liver Diseases"                     = "liver diseases",
  "Septicemia"                         = "septicemia"
)

# NEW: the income groups and education levels from lowest to highest, to suggest the next
# one up. The names on the left must match the UI choices exactly; the text on the right is
# how each level is written inside a sentence.
INCOME_STEPS <- c(
  "Poor"         = "poor",
  "Lower-middle" = "lower-middle",
  "Middle"       = "middle",
  "Upper-middle" = "upper-middle",
  "Rich"         = "rich"
)
EDUCATION_STEPS <- c(
  "No Formal Schooling"                  = "no formal schooling",
  "Primary Education (Elementary School)" = "a primary education (elementary school)",
  "Secondary Education (High School)"     = "a secondary education (high school)",
  "Tertiary Education (Bachelor's degree, Professional, Occupational, Technical or Vocational program" =
    "a tertiary education (bachelor's degree, or a professional, technical or vocational program)",
  "Master's degree"                       = "a master's degree",
  "Doctoral degree"                       = "a doctoral degree"
)
# the level just above `answer`, or NULL if it is unanswered or already the highest
next_step <- function(steps, answer) {
  i <- if (length(answer) == 1) match(answer, names(steps)) else NA
  if (is.na(i) || i == length(steps)) NULL else steps[i + 1]
}

# Someone who quits keeps part of the extra risk, and more of it the later they quit: studies
# find that quitting around 40 wins back about 9 of the 10 years lost, around 60 about 4.
# Returns the number of smokes per week that carries the remaining risk.
after_quitting <- function(smokes, age) {
  if (is.na(age)) age <- 0
  risk_left <- approx(c(30, 40, 50, 60, 80), c(0, 0.1, 0.35, 0.5, 0.7), age, rule = 2)$y
  smokes * risk_left^(1 / factors_cont$power[factors_cont$var == "smk"][1])
}

# NEW: list the lifestyle answers that aren't the healthy choice, each with the
# opening of its sentence and the input value(s) to simulate.
# Unanswered radio buttons (NULL) are not flagged.
lifestyle_changes <- function(inp) {
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  smk <- num(inp[["smk"]])
  drk <- num(inp[["drk"]])
  mpa <- num(inp[["mpa"]])
  hpa <- num(inp[["hpa"]])
  hsd <- num(inp[["hsd"]])
  bmi <- inp[["bmi"]]
  sys <- inp[["sys"]]
  
  out <- list()
  if (isTRUE(smk > 0)) {
    out$smk <- list(phrase = "If you stop smoking", changes = list(smk = after_quitting(smk, num(inp[["cage"]]))))
  }
  if (isTRUE(drk > 0)) {
    out$drk <- list(phrase = "If you stop drinking alcohol", changes = list(drk = 0))
  }
  if (isTRUE(mpa + 2 * hpa < 150)) {
    # keep vigorous minutes as they are and top up moderate minutes to reach 150
    new_mpa <- 150 - 2 * hpa
    out$pa <- list(
      phrase = paste0("If you add ", new_mpa - mpa,
                      " minutes of moderate-intensity exercise per week to reach the recommended 150"),
      changes = list(mpa = new_mpa)
    )
  }
  if (isTRUE(hsd < 7 | hsd > 9)) {
    out$hsd <- list(phrase = "If you sleep 7 hours a night", changes = list(hsd = 7))
  }
  if (length(bmi) == 1 && bmi != HEALTHY_BMI) {
    out$bmi <- list(phrase = "If you reach a normal weight (BMI 18.5-24.9)",
                    changes = list(bmi = HEALTHY_BMI))
  }
  if (length(sys) == 1 && sys != HEALTHY_SYS) {
    out$sys <- list(phrase = "If you bring your blood pressure down to normal (systolic below 120 mmHg)",
                    changes = list(sys = HEALTHY_SYS))
  }
  # Income and education: suggest the next level up. only_if_gain = TRUE leaves the
  # suggestion out when the model doesn't predict a longer life for it.
  inc_up <- next_step(INCOME_STEPS, inp[["inc"]])
  if (!is.null(inc_up)) {
    out$inc <- list(phrase = paste("If you change income group from",
                                   INCOME_STEPS[[inp[["inc"]]]], "to", inc_up),
                    changes = list(inc = names(inc_up)), only_if_gain = TRUE)
  }
  edu_up <- next_step(EDUCATION_STEPS, inp[["edu"]])
  if (!is.null(edu_up)) {
    out$edu <- list(phrase = paste("If you pursue higher education and obtain", edu_up),
                    changes = list(edu = names(edu_up)), only_if_gain = TRUE)
  }
  out
}

# Predicted lifespan if the person made all the healthier choices at once (smoking, alcohol,
# exercise, sleep, weight, blood pressure). Income and education are left out: they are much
# harder to change. Used for the green part of the life bar.
healthier_lifespan <- function(inp) {
  changes <- lifestyle_changes(inp)
  for (ch in changes[!names(changes) %in% c("inc", "edu")]) inp[names(ch$changes)] <- ch$changes
  run_model(inp)$lifespan
}

# NEW: small text helpers
whatif_fmt <- function(x) vapply(round(x, 1), format, "")
whatif_join <- function(x) {
  if (length(x) <= 1) return(x)
  paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}

# NEW: TRUE while every input still has its starting value, i.e. the user hasn't entered
# anything yet. The slider values must match the `value =` of the sliders in the UI.
SLIDER_START <- c(cage = 0, drk = 0, smk = 0, mpa = 0, hpa = 0, hsd = 7)
RADIO_IDS <- c("sex", "race", "cty", "liv", "inc", "edu", "sys", "bmi",
               "hbc", "cvd", "copd", "dia", "dep", "can", "alz",
               "fcvd", "fcopd", "fdia", "fdep", "fcan", "falz")
nothing_entered <- function(inp) {
  sliders_untouched <- all(vapply(names(SLIDER_START), function(id) {
    is.null(inp[[id]]) || inp[[id]] == SLIDER_START[[id]]
  }, logical(1)))
  radios_untouched <- all(vapply(RADIO_IDS, function(id) is.null(answer(inp, id)), logical(1)))
  sliders_untouched && radios_untouched
}

# NEW: the exercise and sleep values that give the longest predicted lifespan, for someone who
# doesn't smoke or drink and has a normal weight and blood pressure. The search stays within
# healthy limits: 7-9 hours of sleep, and at least the recommended 150 active minutes (a
# vigorous minute counts double). hsd can be two values when they are equally good.
best_lifestyle <- function() {
  life <- function(mpa, hpa, hsd) {
    run_model(list(smk = 0, drk = 0, mpa = mpa, hpa = hpa, hsd = hsd,
                   bmi = HEALTHY_BMI, sys = HEALTHY_SYS))$lifespan
  }
  sleep <- 7:9
  by_sleep <- vapply(sleep, function(h) life(150, 0, h), numeric(1))
  hsd <- range(sleep[by_sleep >= max(by_sleep) - 0.05])
  
  grid <- expand.grid(mpa = seq(0, 300, by = 50), hpa = seq(0, 100, by = 25))
  grid <- grid[grid$mpa + 2 * grid$hpa >= 150, ]
  best <- grid[which.max(mapply(life, grid$mpa, grid$hpa, hsd[1])), ]
  list(mpa = best$mpa, hpa = best$hpa, hsd = unique(hsd))
}
# calculated once, when the app starts
BEST_LIFESTYLE <- best_lifestyle()

# NEW: the text of the "What if" card before the user has entered anything
whatif_intro <- function(best = BEST_LIFESTYLE) {
  exercise <- c(
    if (best$mpa > 0) paste(best$mpa, "minutes of moderate-intensity exercise"),
    if (best$hpa > 0) paste(best$hpa, "minutes of vigorous-intensity exercise")
  )
  tagList(
    tags$p("You haven't provided information about yourself yet, but here are the basics of a",
           "healthy lifestyle that maximizes your chances of living as long as possible:"),
    tags$ul(class = "whatif-list",
      tags$li(paste(paste(exercise, collapse = " and "), "per week")),
      tags$li(paste(paste(best$hsd, collapse = " to "), "hours of sleep per night")),
      tags$li("Don't drink alcohol"),
      tags$li("Don't smoke")
    ),
    tags$p(class = "mt-3 mb-0", tags$strong("You got this."))
  )
}

# NEW: compare a simulated model run with the user's current one and write the sentence.
# With only_if_gain = TRUE it returns NULL if the predicted lifespan doesn't go up.
whatif_sentence <- function(phrase, base, sim, only_if_gain = FALSE) {
  # drop in the risk of each cause, 3 largest first
  drops <- data.frame(cause = base$causes$cause,
                      drop = (1 - sim$causes$risk / base$causes$risk) * 100) %>%
    filter(!cause %in% c(CVD_PARTS, OTHER), drop >= 0.05) %>%
    arrange(desc(drop)) %>%
    slice_head(n = 3)
  
  gain <- sim$lifespan - base$lifespan
  if (only_if_gain && !isTRUE(gain >= 0.05)) return(NULL)
  
  le_txt <- if (isTRUE(gain >= 0.05)) {
    paste0("you would increase your predicted lifespan by ", whatif_fmt(gain),
           ifelse(whatif_fmt(gain) == "1", " year", " years"))
  } else if (isTRUE(gain <= -0.05)) {
    paste0("your predicted lifespan would go down by ", whatif_fmt(-gain), " years")
  } else {
    "your predicted lifespan would stay about the same"
  }
  
  if (nrow(drops) > 0) {
    names_txt <- unname(WHATIF_NAMES[drops$cause])
    names_txt[is.na(names_txt)] <- drops$cause[is.na(names_txt)]
    risk_txt <- paste0("you would reduce your risk of dying ",
                       whatif_join(paste0("from ", names_txt, " by ", whatif_fmt(drops$drop), "%")))
    paste0(phrase, ", ", risk_txt, ", and ", le_txt, ".")
  } else {
    paste0(phrase, ", the model shows no drop in your risk for any cause, and ", le_txt, ".")
  }
}

# The chart's Probability axis:
#   "log"     = logarithmic, up to 100 %: each step (1, 10, 100) is ten times the one before
#   "full"    = evenly spaced, 0 to 100 %
#   "bubbles" = evenly spaced, up to just above the largest bubble (cuts off the curve)
Y_AXIS <- "log"

# NEW: chart text color (same dark grey as the page) and font. chart_font() turns the font
# that Shiny reports for the page into the "A, B, sans-serif" text that plotly expects.
CHART_TEXT <- "#212529"
chart_font <- function(page_font) {
  families <- page_font$families
  if (length(families) == 0) families <- c("system-ui", "Helvetica Neue", "Arial", "sans-serif")
  paste(families, collapse = ", ")
}

# UPDATED: which bubbles get their name written on them. All 16 names don't fit at once (the
# small bubbles are crowded near the bottom), so this goes from the most likely cause down
# and writes a name on its bubble or right next to it, only where it doesn't run into another
# name or cover the middle of another bubble. It runs in the
# browser (JavaScript), when the chart is drawn and again after every zoom, pan or resize,
# so zooming in makes the missing names appear. (It replaces pick_labels().)
LABELS_JS <- r"---(
function(el) {
  var pen = document.createElement("canvas").getContext("2d");

  function placeLabels() {
    if (!el._fullLayout || !el.data) return;
    var t = el.data.findIndex(function(d) { return [].concat(d.meta)[0] === "cause-labels"; });
    if (t < 0) return;
    var d = el.data[t], xa = el._fullLayout.xaxis, ya = el._fullLayout.yaxis;
    var font = d.textfont;
    pen.font = font.size + "px " + font.family;
    var h = font.size * 1.25;

    // position (in pixels) and radius of every bubble; the most likely cause comes first
    var bubbles = d.customdata.map(function(c) {
      var b = el.data.find(function(tr) {
        return tr.mode === "markers" && String([].concat(tr.text)[0]).indexOf("Cause: " + c[0]) === 0;
      });
      var x = xa.l2p(c[1]), y = ya.l2p(c[2]);
      return {name: c[0], x: x, y: y, r: b ? [].concat(b.marker.size)[0] / 2 : 0,
              inView: x >= 0 && x <= xa._length && y >= 0 && y <= ya._length};
    });
    var placed = [];
    // the chart's own labels ("Lifespan", "Chance of dying...") are already taken space
    var plot = el.querySelector(".nsewdrag").getBoundingClientRect();
    el.querySelectorAll(".annotation").forEach(function(a) {
      var box = a.getBoundingClientRect();
      if (!box.width) return;
      for (var y = box.top + h / 2; y < box.bottom + h / 2; y += h) {      // line by line
        placed.push({x: box.left + box.width / 2 - plot.left, y: Math.min(y, box.bottom - h / 2) - plot.top, w: box.width});
      }
    });
    var text = [], tx = [], ty = [];     // only the names that are shown
    bubbles.forEach(function(b) {
      if (!b.inView) return;
      var w = pen.measureText(b.name).width + 6;
      // on the bubble: in its middle, or for a big one also a little to the side, up or down
      var onTop = [[0, 0, true]], s = b.r * 0.6;
      if (b.r >= 14) {
        [[-s, 0], [s, 0], [0, s], [0, -s], [-s, s], [s, s], [-s, -s], [s, -s]].forEach(function(o) {
          onTop.push([o[0], o[1], true]);
        });
      }
      var nextTo = [[0, -b.r - h / 2], [0, b.r + h / 2], [b.r + w / 2, 0], [-b.r - w / 2, 0]];
      // small bubbles would disappear behind their name, so try next to them first
      var spots = b.r >= 14 ? onTop.concat(nextTo) : nextTo.concat(onTop);
      for (var k = 0; k < spots.length; k++) {
        var cx = b.x + spots[k][0], cy = b.y + spots[k][1];
        var inside = cx - w / 2 >= 0 && cx + w / 2 <= xa._length &&
                     cy - h / 2 >= 0 && cy + h / 2 <= ya._length;
        var free = placed.every(function(p) {
          return Math.abs(p.x - cx) >= (p.w + w) / 2 || Math.abs(p.y - cy) >= h;
        });
        var clear = bubbles.every(function(o) {
          var samePlace = Math.abs(o.x - b.x) < 2 && Math.abs(o.y - b.y) < 2;
          if (samePlace || !o.inView) return true;
          var isOnTop = spots[k][2] === true;
          // a name on its own bubble may cross another big bubble; a name next to its
          // bubble may not sit inside another one, because it would seem to belong there
          if (isOnTop && o.r >= 14) return true;
          if (!isOnTop && Math.hypot(o.x - cx, o.y - cy) < o.r + h / 2) return false;
          return Math.abs(o.x - cx) >= w / 2 + 2 || Math.abs(o.y - cy) >= h / 2 + 2;
        });
        if (inside && free && clear) {
          placed.push({x: cx, y: cy, w: w});
          text.push(b.name); tx.push(xa.p2l(cx)); ty.push(ya.p2l(cy));
          return;
        }
      }
    });
    Plotly.restyle(el, {text: [text], x: [tx], y: [ty]}, [t]);
  }

  // the chart is redrawn when an answer changes: replace the old listener, don't add another
  if (el._placeLabels) el.removeListener("plotly_relayout", el._placeLabels);
  el._placeLabels = placeLabels;
  el.on("plotly_relayout", placeLabels);
  placeLabels();
  if (document.fonts) document.fonts.ready.then(placeLabels);   // once the font has loaded
}
)---"


# SERVER -----------------------------------------------------------------------
# The Section below serve to define the "server" function for the server to create/use the R components for the app.

server <- function(input, output, session){
  
  # The user's current answers. Only the questionnaire is read: `input` also contains the
  # chart's own events (zoom, hover), which must not trigger a new calculation.
  answers <- reactive({
    ids <- c(names(SLIDER_START), RADIO_IDS)
    setNames(lapply(ids, function(id) input[[id]]), ids)
  })
  # The model's result for those answers (see run_model() above)
  result <- reactive({
    run_model(answers())
  })
  
  # one row per cause, rounded and with the tooltip text, for the list and the chart
  cod_react <- reactive({
    result()$causes %>%
      mutate(probability = round(probability, 1), age = round(age)) %>%
      arrange(desc(pop)) %>%
      mutate(cause = factor(cause, cause)) %>%
      mutate(text = paste0("Cause: ", cause, "\nProbability (%): ", probability,
                           "\nAverage Age of Death: ", age,
                           "\nDeaths per year (US): ", format(pop, big.mark = ",", trim = TRUE)))
  })
  
  # most likely cause first, "All other causes" at the end
  cod_react_ordered <- reactive({
    d <- cod_react()
    d[order(d$cause == OTHER, -d$probability), ]
  })
  
  # under the Race question: say so when the answer can't be used for this country
  output$race_note <- renderUI({
    if (is.null(answer(answers(), "race"))) return(NULL)
    country <- result()$country
    if (is.null(race_risk(answers(), country))) {
      tags$p(class = "small text-muted", paste0("There are no figures for this group in ", country,
             " yet, so this answer doesn't change your result."))
    }
  })
  
  # the predicted lifespan, at the top of the results, +/- one standard deviation
  output$lifespan_title <- renderText({
    if (nothing_entered(answers())) "Average lifespan in the United States" else "Your predicted lifespan"
  })
  output$lifespan <- renderUI({
    tags$div(class = "lifespan",
      tags$span(class = "lifespan-years", paste(round(result()$lifespan), "years")),
      tags$span(class = "lifespan-sd", title = "Plus or minus one standard deviation",
                tags$span(class = "lifespan-pm", "\u00b1"), tags$span(class = "lifespan-sd-years", round(result()$sd)))
    )
  })
  
  #///////////////////////////////////////////////////////////////////////////////   
  #create textoutput for all of the causes in order of decreasing probability.
  
  lapply(seq_along(CAUSES), function(i) {
    output[[paste0("textcause", i)]] <- renderText({ as.character(cod_react_ordered()$cause[i]) })
    output[[paste0("textprob", i)]] <- renderText({ cod_react_ordered()$probability[i] })
    output[[paste0("textage", i)]] <- renderText({ cod_react_ordered()$age[i] })
  })
  
  # WHAT IF ----------------------------------------------------------------------
  # NEW: for each unhealthy lifestyle answer, rerun run_model() with only that answer
  # changed and describe the difference from the user's current prediction.
  output$whatif <- renderUI({
    inp <- answers()
    if (nothing_entered(inp)) return(whatif_intro())
    
    changes <- lifestyle_changes(inp)
    
    base <- result()
    sentences <- lapply(changes, function(ch) {
      sim_inp <- inp
      sim_inp[names(ch$changes)] <- ch$changes
      txt <- whatif_sentence(ch$phrase, base, run_model(sim_inp), isTRUE(ch$only_if_gain))
      if (!is.null(txt)) tags$li(txt)
    })
    sentences <- Filter(Negate(is.null), sentences)
    
    if (length(sentences) == 0) {
      return(tags$p("Your lifestyle answers already match the healthy targets",
                    "(no smoking, no alcohol, at least 150 active minutes a week,",
                    "7-9 hours of sleep, normal weight and normal blood pressure)."))
    }
    
    tagList(
      tags$p("Based on your answers, here are a few lifestyle suggestions to increase your lifespan:"),
      tags$ul(class = "whatif-list", unname(sentences))
    )
  })
  
  # PLOT -------------------------------------------------------------------------
  # Set bubble plot (ggplot) parameters

  # LAYOUT UPDATE: the chart adapts to the space it has.
  #  - narrow() is TRUE when the chart is less than 450 px wide. The chart is only redrawn
  #    when that changes; other size changes are handled by plotly in the browser.
  #  - Narrow charts (phones) get smaller bubbles, tighter margins, no toolbar, and no
  #    drag-to-zoom, so that swiping on the chart scrolls the page instead of panning it.
  #  - Names are only written where they fit, and more appear when zooming in (see LABELS_JS
  #    above). Every bubble has its tooltip: hover on a computer, tap on a phone.
  is_narrow <- reactiveVal(FALSE)
  observe({
    w <- session$clientData$output_bubble_width
    if (isTRUE(w > 0)) is_narrow(w < 450)
  })

  ({
    output$bubble <- renderPlotly({
      narrow  <- is_narrow()
      # "All other causes" isn't one cause of death, so it isn't drawn
      dat     <- droplevels(filter(cod_react(), cause != OTHER))
      x_max   <- max(100, dat$age + 5)
      
      # UPDATED: chart text. The font is read from the page itself, so the chart always uses
      # the same one as the rest of the app. Sizes are in pixels (the app's text is 16 px).
      font    <- chart_font(getCurrentOutputInfo()$font())
      px_axis_title <- if (narrow) 14 else 16
      px_axis_text  <- if (narrow) 13 else 15
      px_label      <- if (narrow) 11 else 13
      pt      <- function(px) px * 72 / 96            # ggplot2 theme sizes are in points
      labels  <- dat[order(-dat$probability), ]       # most likely cause first
      labels  <- labels[!is.na(labels$age) & !is.na(labels$probability), ]
      # axis title: standoff = the gap in pixels between the numbers and the title. The y-axis
      # gets 4 more because its title is rotated; to the eye the two gaps are then the same.
      gap <- if (narrow) 8 else 12
      axis_title <- function(text, standoff) {
        list(text = text, standoff = standoff,
             font = list(family = font, size = px_axis_title, color = CHART_TEXT))
      }

      # Y-AXIS: the bubbles and the curve are both percentages, so they share the axis.
      # On a log scale there is no zero: it starts at 0.1, 0.2 or 0.5 %, just below the
      # smallest bubble. Anything smaller is drawn at the bottom edge (the tooltip is exact).
      log_axis <- Y_AXIS == "log"
      y_max    <- if (Y_AXIS == "bubbles") min(100, max(dat$probability) * 1.3) else 100
      y_min    <- if (log_axis) max(0.1, c(0.1, 0.2, 0.5)[c(0.1, 0.2, 0.5) <= min(dat$probability) * 0.75]) else 0
      y_pos    <- function(percent) if (log_axis) log10(pmax(percent, y_min)) else percent
      y_range  <- if (log_axis) c(log10(y_min), if (narrow) 2.24 else 2.32) else c(0, y_max * 1.12)
      y_ticks  <- if (log_axis) {
        ticks <- c(0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 50, 100)
        list(tickmode = "array", tickvals = log10(ticks), ticktext = as.character(ticks))
      } else list(tickmode = "auto", nticks = 7)
      label_data <- unname(Map(list, as.character(labels$cause), labels$age, y_pos(labels$probability)))
      
      # CURVE: chance of having died by each age (the inverse of a survival curve)
      life    <- round(result()$lifespan)
      sd      <- round(result()$sd)
      bar_y   <- if (narrow) 1 else 0.975   # height of the error bar (1 = top); on desktop it stays clear of the toolbar
      curve   <- filter(result()$curve, age <= x_max + 5)
      # on a log scale the curve comes in from the bottom edge: keep the last point below it
      if (log_axis) curve <- curve[max(1, sum(curve$died < y_min)):nrow(curve), ]
      on_left <- function(x) (x - input$cage) / (x_max - input$cage) > 0.5   # side with room
      
      # LIFE BAR: years ahead (blue), years gained with healthier choices (green), rest (grey)
      average   <- nothing_entered(answers())
      life_best <- if (average) life else max(life, round(healthier_lifespan(answers())))
      bar_end   <- x_max + 5
      px_per_year <- (if (narrow) 270 else isolate(max(session$clientData$output_bubble_width, 450)) - 90) /
        (bar_end - input$cage)
      fits <- function(years, ...) {                    # the longest text that fits, or none
        for (txt in c(...)) if (nchar(txt) * px_label * 0.6 + 8 < years * px_per_year) return(txt)
        ""
      }
      # side of the dashed line for the word "Lifespan": away from the curve
      life_left <- if (Y_AXIS != "bubbles") on_left(life) else curve$died[which.min(abs(curve$age - life))] < y_max
      # the curve's name: to the right of its upper part if there is room, else to the left of
      # its lower part (both are away from the bubbles and the dashed line)
      upper      <- curve[which.min(abs(curve$died - 0.75 * y_max)), ]
      room_right <- Y_AXIS == "full" && (bar_end - upper$age) * px_per_year > px_label * 9
      point_at   <- function(percent) curve[which.min(abs(curve$died - percent)), ]
      left_spots <- switch(Y_AXIS, log = c(18, 30), full = 20, bubbles = 0.6 * y_max)
      left_spots <- Filter(function(d) (point_at(d)$age - input$cage) * px_per_year > px_label * 8, left_spots)
      if (!room_right && length(left_spots) == 0) {                     # no room on the left
        room_right <- TRUE
        upper      <- point_at(0.9 * y_max)
      }
      name_at <- if (room_right) upper else point_at(left_spots[1])
      
      ahead <- life - input$cage
      gain  <- life_best - life
      bar <- data.frame(
        from  = c(input$cage, life, life_best),
        years = c(ahead, gain, max(bar_end - life_best, 0)),
        fill  = c(COLORS$lifespan, COLORS$gain, COLORS$rest),
        ink   = c("#ffffff", "#000000", "#212529"),
        label = c(if (average) fits(ahead, paste("Average lifespan:", life, "years"), as.character(life))
                  else fits(ahead, paste(ahead, "more years predicted"), paste(ahead, "years"), as.character(ahead)),
                  fits(gain, paste0("+", gain, " with healthier choices"), paste0("+", gain, " years"), paste0("+", gain)),
                  ""),
        hover = c(paste0(if (average) "Average lifespan: " else "Predicted lifespan: ", life),
                  paste0("With healthier choices: ", life_best, " (+", gain, ")"), "")
      )
      bar <- bar[bar$years > 0, ]

      p <- ggplot(dat, aes(x=age, y=y_pos(probability), size = pop, color = cause, text=text)) +
        geom_point(alpha = BUBBLE_OPACITY) + #use this line to make bubble +or- transparent
        scale_size(range = if (narrow) c(2, 14) else c(2, 30), name="Population (M)") +
        #coord_fixed() +
        bubble_scale +
        theme_minimal(base_family = font) +
        scale_x_continuous(limits = c(input$cage, x_max), breaks = if (narrow) seq(20, 100, 20) else c(10,20,30,40,50,60,70,80,90,100)) + #use this line to specify the x-axis range and tick positions
        scale_y_continuous(limits = y_range, expand = expansion(0)) +
        theme(legend.position = "none",
              panel.grid.minor = element_blank(),
              axis.title = element_blank(),            # added in plotly::layout() below
              axis.text  = element_text(size = pt(px_axis_text), color = CHART_TEXT))
      if (narrow) p <- p + theme(plot.margin = margin(6, 6, 6, 6))

      chart <- ggplotly(p, tooltip="text") %>%
        add_trace(x = curve$age, y = y_pos(curve$died), type = "scatter", mode = "lines",
                  line = list(color = COLORS$curve, width = 1.25), meta = "lifespan-curve",
                  text = paste0("Chance of dying before age ", curve$age, ": ",
                                format(round(curve$died, 1), nsmall = 1, trim = TRUE), " %"),
                  hoverinfo = "text", showlegend = FALSE, inherit = FALSE) %>%
        # the life bar: one row of its own (yaxis2) under the bubbles, on the same age axis
        add_trace(type = "bar", orientation = "h", x = bar$years, base = bar$from, y = rep(0, nrow(bar)),
                  yaxis = "y2", width = 1, marker = list(color = bar$fill, line = list(width = 0)),
                  text = bar$label, textposition = "inside", insidetextanchor = "middle", textangle = 0,
                  insidetextfont = list(family = font, size = px_label, color = bar$ink),
                  hovertext = bar$hover, hoverinfo = "text", showlegend = FALSE, inherit = FALSE) %>%
        # the names of the causes; LABELS_JS decides which ones are shown
        add_trace(x = labels$age, y = y_pos(labels$probability), customdata = label_data,
                  text = "", type = "scatter", mode = "text", textposition = "middle center",
                  textfont = list(family = font, size = px_label, color = "black"),
                  meta = "cause-labels", hoverinfo = "skip",
                  showlegend = FALSE, inherit = FALSE) %>%
        # hide the Plotly logo and the select/lasso buttons; no toolbar and no drag on phones
        plotly::config(displaylogo = FALSE,
                       modeBarButtonsToRemove = c("select2d", "lasso2d"),
                       displayModeBar = if (narrow) FALSE else "hover") %>%
        plotly::layout(dragmode = if (narrow) FALSE else "zoom",
                       # tickmode "auto": the axis numbers adapt when zooming in
                       xaxis = list(title = axis_title("Age at death (years)", gap), automargin = TRUE,
                                    tickmode = "auto", nticks = if (narrow) 6 else 12, anchor = "y2"),
                       yaxis = c(y_ticks, list(
                         title = axis_title(if (log_axis) "Probability (%), log scale" else "Probability (%)", gap + 4),
                         automargin = TRUE, domain = c(0.09, 1))),
                       yaxis2 = list(domain = c(0, 0.065), range = c(-0.5, 0.5), fixedrange = TRUE,
                                     visible = FALSE, anchor = "x"),
                       barmode = "overlay",
                       hoverlabel = list(font = list(family = font, size = 14)),
                       annotations = list(list(x = life, y = bar_y, yref = "paper", showarrow = FALSE,
                                               text = paste("Lifespan:", life), yanchor = "top",
                                               yshift = if (narrow) -3 else -8,   # just under the error bar
                                               hovertext = paste0(life, " years \u00b1 ", sd, " (one standard deviation)"),
                                               xanchor = if (life_left) "right" else "left", xshift = if (life_left) -10 else 10,
                                               font = list(family = font, size = px_label + 1,
                                                           color = COLORS$lifespan)),
                                          list(x = name_at$age, y = y_pos(name_at$died), showarrow = FALSE,
                                               text = if (narrow) "Dying before<br>this age" else "Chance of dying<br>before this age",
                                               xanchor = if (room_right) "left" else "right",
                                               xshift = if (room_right) 8 else if (narrow) -28 else -10, yshift = if (room_right) -4 else if (narrow) 24 else 6,
                                               yanchor = if (room_right) "top" else "bottom", align = if (room_right) "left" else "right",
                                               font = list(family = font, size = px_label,
                                                           color = COLORS$curve_text)))) %>%
        plotly_build()
      # The dashed line, with an error bar on top of it: the predicted lifespan +/- one standard
      # deviation. (Set here because ggplotly() has shapes of its own.) The bar stays between the
      # current age and the end of the axis; an end that is cut there gets no cap.
      red_line <- function(x0, x1, dash = "solid", ...) {
        c(list(type = "line", x0 = x0, x1 = x1, xref = "x", yref = "paper",
               line = list(color = COLORS$lifespan, width = 2, dash = dash)), list(...))
      }
      cap  <- function(x) red_line(x, x, ysizemode = "pixel", yanchor = bar_y, y0 = -6, y1 = 6)
      ends <- c(life - sd, life + sd)
      seen <- c(max(ends[1], input$cage), min(ends[2], bar_end))
      chart$x$layout$shapes <- c(
        list(red_line(life, life, dash = "dash", y0 = 0, y1 = bar_y, layer = "below"),
             red_line(seen[1], seen[2], y0 = bar_y, y1 = bar_y)),
        lapply(ends[ends == seen], cap))
      # outline of the bubbles: on or off with BUBBLE_BORDER
      chart$x$data <- lapply(chart$x$data, function(tr) {
        if (identical(tr$mode, "markers")) tr$marker$line <- list(color = "rgba(14,56,81,0.45)", width = if (BUBBLE_BORDER) 1 else 0)
        tr
      })
      # draw the curve first, so that it is behind the bubbles
      is_curve <- vapply(chart$x$data, function(tr) identical(as.character(tr$meta)[1], "lifespan-curve"), logical(1))
      chart$x$data <- c(chart$x$data[is_curve], chart$x$data[!is_curve])
      htmlwidgets::onRender(chart, LABELS_JS)
      #the code below is related to legend display.
      #       layout(legend=list(xanchor='Right',
      #                           yanchor='top',
      #                           title = NA,
      #                           itemsizing='constant'
      #        ))

    })

  })
}

#this knits together the ui and the server function.
shinyApp(ui = ui, server = server)

# The app code ends here
