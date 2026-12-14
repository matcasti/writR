#' Simulated Stroop task with a between and a within factor
#'
#' Reaction times of 60 simulated subjects (30 men, 30 women) in a Stroop
#' task measured at three times. Each subject has their own baseline, so the
#' repeated measures are correlated; scores rise over time in men and fall in
#' women (an interaction). Made with `data-raw/stroop.R`.
#'
#' @format A data frame with 180 rows and 4 columns:
#' \describe{
#'   \item{subject}{Subject identifier (factor, `S01` to `S60`).}
#'   \item{gender}{Between-subject factor: `male` or `female`.}
#'   \item{time}{Within-subject factor: `pre`, `mid` or `post`.}
#'   \item{score}{Reaction time, in milliseconds.}
#' }
#' @source Simulated for writR.
#' @seealso [k_sample()], [rm_anova()], [aov_r()] and [pairwise_test()] use it
#'   in their examples.
#' @examples
#' head(stroop)
#' aov_r(stroop, score, between = gender, within = time, rowid = subject)
"stroop"

#' Presidential approval in two surveys of the same voters
#'
#' Approval of the US president by the same 1600 voters in two surveys a
#' month apart: the classic example of McNemar's test.
#'
#' @format A data frame with 1600 rows and 3 columns:
#' \describe{
#'   \item{voter}{Voter identifier.}
#'   \item{first}{Opinion in the first survey: `approve` or `disapprove`.}
#'   \item{second}{Opinion in the second survey.}
#' }
#' @source Agresti, A. (2007). *An introduction to categorical data analysis*
#'   (2nd ed., table 8.1). Wiley. \doi{10.1002/0470114754}
#' @seealso [contingency()].
#' @examples
#' table(approval$first, approval$second)
#' contingency(approval, first, second, paired = TRUE)
"approval"

#' Simulated two-arm trial of an exercise programme
#'
#' 120 simulated adults with high blood pressure, randomised to usual care or
#' a 12-week exercise programme. It has numeric and categorical baseline
#' variables for a "Table 1", a before-after outcome and a skewed count, so
#' that most functions of the package can be tried on it. The programme lowers
#' systolic pressure by about 6 mmHg more than usual care. Made with
#' `data-raw/clinic.R`; no real patient is included.
#'
#' @format A data frame with 120 rows and 10 columns:
#' \describe{
#'   \item{id}{Patient identifier.}
#'   \item{arm}{`control` (usual care) or `exercise`.}
#'   \item{sex}{`female` or `male`.}
#'   \item{age}{Age in years.}
#'   \item{bmi}{Body mass index, kg/m^2 (slightly right-skewed).}
#'   \item{smoker}{Current smoker: `no` or `yes`.}
#'   \item{activity}{Physical activity at baseline: `low`, `moderate` or `high`.}
#'   \item{sbp_pre, sbp_post}{Systolic blood pressure (mmHg) before and after
#'     the 12 weeks.}
#'   \item{steps}{Daily steps at the end of the programme (right-skewed, higher with more reported activity and in the exercise arm).}
#' }
#' @source Simulated for writR.
#' @seealso [table_one()], [two_sample()], [equivalence_test()],
#'   [corr_test()] and [contingency()] use it in their examples.
#' @examples
#' table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "sbp_pre"))
#' clinic$change <- clinic$sbp_post - clinic$sbp_pre
#' two_sample(clinic, arm, change)
"clinic"
