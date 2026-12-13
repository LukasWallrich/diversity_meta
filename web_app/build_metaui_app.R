# Builds the online explorer for Wallrich et al. (2024) with metaUI.
# Run from the repository root: Rscript web_app/build_metaui_app.R
# The app is written to web_app/metaui_app/ and deployed from there.
# metaUI is needed only to build; the generated app lists its own CRAN dependencies.
suppressPackageStartupMessages({library(metaUI); library(dplyr); library(forcats)})
stopifnot(packageVersion("metaUI") >= "0.2.0.9051") # required direction, bias switch, fits within 1 GB, exact refits near 0

my_data <- readRDS("SM2 - Analysis/data/full_dataset.rds")
refs <- readRDS("web_app/references.rds")

filters <- c("Domain" = "domain", "Sub-Domain" = "sub_dom", "Year" = "year_merged", "Country" = "country_grp",
  "Publication type" = "pub_status", "Article focus" = "art_focus", "Top management team" = "tmt",
  "Student sample" = "stud_sample", "Industry sector" = "ind_sector", "Team function" = "team_function",
  "Diversity concept" = "meas_type", "Performance measure" = "objective_rater", "Complexity" = "complexity",
  "Interdependence" = "interdep", "Longevity" = "longevity", "Power distance" = "power_distance", "Collectivism" = "collectivism")

# full_dataset.rds holds the unadjusted SE of the reported r, sqrt((1 - r^2) / (n - 2)); it serves the
# uncorrected computation, and se becomes the SE of the attenuation-corrected r.
my_data <- my_data %>% mutate(
  var_rep = se^2,
  se = sqrt(var_adj),
  p_value = 2 * (1 - pt(abs(r_adj / se), n_teams - 2)),
  country_grp = fct_lump_min(country, 3),
  pub_status = case_when(pub_status == "Published" ~ "Article/book chapter", .default = pub_status),
  art_focus = case_when(art_focus == "focal H" ~ "focal hypotheses", art_focus == "auxiliary H" ~ "auxiliary hypotheses",
    art_focus == "descriptive" ~ "descriptive results", .default = NA),
  objective_rater = fct_collapse(rater, "Objective" = "Objective",
    "Subjective" = c("Subjective - self", "Subjective - supervisor", "Subjective - external"))) %>%
  mutate(across(unname(filters), ~ if (!is.numeric(.x)) as.factor(.x) else .x)) %>%
  # Ordered categories keep their natural order in the filters and tables; levels not listed follow.
  mutate(across(c(complexity, interdep), ~ fct_relevel(.x, intersect(c("low", "medium", "high"), levels(.x)))),
    longevity = fct_relevel(longevity, intersect(c("hours", "days", "weeks", "months", "years", "stable"), levels(longevity))))

# Label typo in the coded data, corrected for display only.
my_data <- my_data %>% mutate(team_function = fct_recode(team_function, "Military personnel" = "Military personell"))

# Some BibTeX entries carry HTML-escaped ampersands from their source; restore BibTeX's \&.
refs <- refs %>% mutate(bibtex = gsub("&amp;", "\\&", gsub("{\\&}amp$\\mathsemicolon$", "{\\&}", bibtex, fixed = TRUE), fixed = TRUE))

# Citations label sources and studies. Five citations cover two sources each; they stay separate sources.
refs <- refs %>% group_by(citation) %>%
  mutate(citation = if (n() > 1L) paste0(citation, " [source ", row_number(), "]") else citation) %>% ungroup()
my_data <- my_data %>%
  left_join(select(refs, id = metaUI__article_label, citation, link, reference, bibtex), by = "id") %>%
  group_by(id) %>%
  # articlestudy is "<id>/<study>/<sample>"; a label names only the parts that vary within its source.
  mutate(.part = sub(paste0(id[1], "/"), "", articlestudy, fixed = TRUE),
    .study = sub("/.*$", "", .part), .sample = sub("^[^/]*/", "", .part),
    study_name = if (n_distinct(articlestudy) == 1L) citation else paste0(citation, ", ",
      if (n_distinct(.study) > 1L && n_distinct(.sample) > 1L) paste0("study ", .study, ", sample ", .sample)
      else if (n_distinct(.study) > 1L) paste0("study ", .study) else paste0("sample ", .sample))) %>%
  select(-.part, -.study, -.sample) %>%
  ungroup() %>%
  # Each effect is named by its diversity and performance measures; effects that share both (such as repeated
  # waves) are counted, "(2 of 9)".
  mutate(effect_label = paste0(coalesce(div_specific, as.character(sub_dom)), " · ", name_perf)) %>%
  group_by(articlestudy, effect_label) %>%
  mutate(effect_label = if (n() > 1L) paste0(effect_label, " (", row_number(), " of ", n(), ")") else effect_label) %>%
  ungroup()
stopifnot(!anyNA(my_data$citation), n_distinct(my_data$citation) == n_distinct(my_data$id),
  nrow(distinct(my_data, study_name, articlestudy)) == n_distinct(my_data$articlestudy),
  n_distinct(my_data$study_name) == n_distinct(my_data$articlestudy))

# The paper pooled attenuation-corrected correlations on the r scale, so the models fit r.
# The publication-bias analyses use Fisher's z (metaUI's rule for r-scale data).
# Visitors can switch to the reported, uncorrected correlations; both fit r and keep every effect.
shiny_data <- prepare_data(my_data, article_label = "citation", study_label = "study_name", es_field = "r_adj",
  se = "se", pvalue = "p_value", sample_size = "n_teams", variance = "var_adj", filters = filters,
  es_type = "COR", es_id = "effect_id", es_label = "effect_label", variance_scale = "r", fitting_scale = "r", direction = "positive",
  primary_label = "Attenuation-corrected r",
  primary_justification = "Correlations corrected for attenuation due to measurement unreliability, as in the paper's main analyses.",
  alternatives = list("Uncorrected r" = list(es_field = "r_rep", variance = "var_rep", es_type = "COR", variance_scale = "r",
    justification = paste("The correlations as reported, without the paper's correction for unreliability,",
      "with sampling variance (1\u00a0\u2212\u00a0r\u00b2)\u00a0/\u00a0(n\u00a0\u2212\u00a02), as in the paper."))))

# metaUI's default multilevel model is the paper's main analysis (SM2 - Analysis/2_main_meta.Rmd): metafor::rma.mv
# with REML, random effects for studies and effects within studies, sampling errors within a study correlated
# at .6 (metafor::vcalc), and t tests with containment degrees of freedom. The app marks it "as in paper".
models <- metaui_default_models()
primary <- "Random-Effects Multilevel Model"

info <- my_data %>% distinct(study = study_name, .keep_all = TRUE) %>%
  transmute(study, url = link, title = as.character(title), reference, bibtex)

generate_shiny(shiny_data, dataset_name = "Diversity and team performance",
  eff_size_type_label = "Correlation (r)", models = models,
  primary_model = primary, study_info = info, save_to_folder = "web_app/metaui_app",
  launch_app = FALSE, overwrite = TRUE,
  citation = paste0("Please cite the paper when using this app or its data:<br/>Wallrich, L., Opara, V., Wesołowska, M., Barnoth, D., &amp; Yousefi, S. (2024). ",
    "The relationship between team diversity and team performance: Reconciling promise and reality through a ",
    "comprehensive meta-analysis registered report. <em>Journal of Business and Psychology, 39</em>, 1303–1354. ",
    "<a href='https://doi.org/10.1007/s10869-024-09977-0'>https://doi.org/10.1007/s10869-024-09977-0</a>",
    "<br/><b>Read the paper:</b> <a href='https://doi.org/10.1007/s10869-024-09977-0'>Published article</a> | ",
    "<a href='https://eprints.bbk.ac.uk/id/eprint/53930/'>Open-access version (Birkbeck repository)</a>"),
  contact = "Lukas Wallrich (<a href='mailto:l.wallrich@bbk.ac.uk'>l.wallrich@bbk.ac.uk</a>)",
  osf_link = "https://github.com/LukasWallrich/diversity_meta",
  # The paper reports 80% credibility (prediction) intervals.
  options = list(selection_list_threshold = 3, fit_cache_entries = 3L, prediction_level = 80, primary_note = "as in paper",
    intro = paste("How does team diversity relate to team performance? Explore the 2,638 correlations from",
      "Wallrich et al. (2024) by domain, setting and team. Positive values mean that more diverse teams performed better.")))
