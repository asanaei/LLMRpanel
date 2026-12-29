# FocusGroup's data-raw/anes_2024_personas/make_personas.R builds the data
# that both packages ship.

#' Persona profiles of 100 respondents to the ANES 2024 Time Series Study
#'
#' Each row describes one respondent to the American National Election
#' Studies (ANES) 2024 Time Series Study. [panel_from_personas()] uses
#' these records to build personas. FocusGroup ships the same data.
#'
#' @format A data frame with 100 rows and 123 columns. It omits ANES
#'   case identifiers. Column prefixes identify groups of variables.
#'   For example, `startsWith(names(x), "att_iss_")` selects issue positions.
#'   \itemize{
#'     \item `demo_` covers 17 demographic fields including age band, sex,
#'       education, race/ethnicity, marital status, household income, religion
#'       and its importance, religious attendance, census region, rural-urban
#'       self-identification, employment status, home ownership, children in
#'       the household, union household, military service, and attention to
#'       politics.
#'     \item `att_id_` covers 9 fields on party identification, ideology, and
#'       vote choice.
#'     \item `att_aff_` includes 18 feeling thermometers toward candidates,
#'       parties, institutions, and groups.
#'     \item `att_eval_` covers 14 evaluations including approval of the
#'       President, Congress, and the Supreme Court, the economy, personal
#'       finances, feelings about the country, and which party would better
#'       handle the economy and immigration.
#'     \item `att_iss_` covers 47 issue positions, among them taxes and spending,
#'       immigration, guns, climate, health care, abortion, policing, race,
#'       and foreign policy.
#'     \item `att_val_` covers 17 fields on trust, values, and views of democracy.
#'     \item `ideology_score` orders respondents from liberal to conservative.
#'       See Details for the calculation.
#'   }
#'   All other columns contain text.
#'   \itemize{
#'     \item An answer with a value label is written as that label without its
#'       code ("Strong Democrat", "Favor a great deal"). Parenthetical
#'       qualifiers are kept, and the interviewer notes "\{VOL\}" and
#'       "\{SPECIFY\}" are removed. The four immigration policy labels
#'       (V241386) come from the codebook in full. The Stata file cuts
#'       them at 80 characters.
#'     \item The six 7-point scales that ANES labels only at their ends are
#'       written with both endpoints, as in "5 on a scale from 1
#'       (Government should provide many fewer services) to 7 (Government
#'       should provide many more services)".
#'     \item Feeling thermometers are written as "70 on a 0-100 feeling
#'       thermometer".
#'     \item "Haven't thought much about this" is kept as an answer where ANES
#'       offered it.
#'     \item The build script groups ages into six bands and records
#'       children in the household as "Yes" or "No". It rewrites the full
#'       employment labels without the "R " prefix, as in
#'       "Retired (if also working, working < 20 hrs/wk)".
#'       It records religious attendance as "Never" for respondents who said
#'       they never attend services (V241439 = 2), who were not asked how
#'       often (V241440).
#'     \item `NA` marks missing data, including refusals, don't know responses,
#'       inapplicable items, and no post-election interview. It also marks
#'       thermometer ratings outside 0-100 ("don't know where to rate", "don't
#'       recognize"). The 100 rows contain 246 such cells, mostly in vote
#'       items that do not apply to everyone.
#'   }
#'
#'   The data frame stores its documentation in attributes.
#'   \itemize{
#'     \item `dictionary` contains one row per field except `ideology_score`.
#'       `handle` names the column. `question` gives the short label that
#'       accompanies the answer, such as "Abortion position". `anes_variable`
#'       identifies the ANES variable. `domain` identifies the group of fields.
#'       `wording` gives the codebook question. `wording_variable` and
#'       `wording_page` identify its source variable and starting page.
#'       `wording_status` is "verbatim" for the variable's own question
#'       or "from_source_item" for the question behind a summary variable
#'       (V241221 for party identification). "stem_only" means the codebook
#'       prints a shared question and the scale endpoints identify the
#'       topic. "none" means there is no single question and `wording`
#'       is `NA`, as for census region and age.
#'     \item `demographic_fields` lists the names of the demographic columns.
#'     \item `n_demographics` is 17 and `n_attitudes` is 105.
#'     \item `source` and `citation` identify the version of the ANES release.
#'     \item `build` records the R and package versions, the md5 sums of the
#'       two ANES files, the sampling seed, and the label overrides.
#'     \item `build_audit` compares the number of `NA` cells with the
#'       number of missing-data codes in the raw file for the same
#'       respondents. The counts agree for each field.
#'   }
#'
#' @details
#' Of the 5,521 respondents, 4,710 completed both interviews without
#' using paper and answered at least 75 percent of the 122 fields.
#' The build script first drew one respondent from each uncovered category
#' of party identification, race/ethnicity and liberal-conservative
#' self-placement (seed 110). Each subsequent draw added the person
#' whose nearest neighbor in the sample was farthest away. The Gower
#' distance used relative weights of 0.25 each for demographics and
#' identity, 0.20 for thermometers, and 0.15 each for evaluations,
#' issues and values.
#'
#' The sample favors unusual combinations of answers and carries no
#' survey weights. For example, 38 of the 100 have no recorded 2024
#' presidential vote, compared with 18.5 percent of eligible respondents.
#'
#' `ideology_score` comes from a one-dimensional graded-response item response
#' model fitted to 89 attitude items over the 4,710 eligible respondents.
#' The build script orders most categories by ANES code. It puts "Both"
#' between the two alternatives on the child-trait items. It groups
#' thermometers into five bands and excludes off-scale answers such as
#' "Haven't thought much about this".
#'
#' The build script averages standardized party identification and
#' liberal-conservative self-placement. It uses the available measure
#' when one is missing. It reverses the order of categories for items
#' that correlate negatively with this average. It standardizes the
#' expected a posteriori scores over the eligible respondents and
#' orients them so that low scores are liberal and high scores are
#' conservative. The scores correlate with the combined measure at 0.89
#' among eligible respondents and 0.58 among the 100 selected respondents.
#' The selected respondents' scores have a standard deviation of 0.55.
#'
#' The data exclude items on sexual orientation and gender identity,
#' restricted-use variables, geography below the census region, open-ended
#' answers, and items asked only of the spouse/partner sample, only on paper,
#' or only of the GSS re-interview sample.
#'
#' @source American National Election Studies. 2026. ANES 2024 Time Series
#'   Study Full Release \[dataset and documentation\]. May 19, 2026 version.
#'   www.electionstudies.org. Work that uses these profiles
#'   should cite ANES. ANES bears no responsibility for the analyses or
#'   interpretations presented here.
#' @keywords datasets
#' @examples
#' personas <- LLMRpanel::anes_2024_personas
#' dim(personas)
#' dictionary <- attr(personas, "dictionary")
#' dictionary[dictionary$handle == "att_iss_abortion_position",
#'            c("question", "wording", "wording_status")]
#' table(personas$att_id_party_identification)
#' issues <- personas[, startsWith(names(personas), "att_iss_")]
#' ncol(issues)
"anes_2024_personas"
