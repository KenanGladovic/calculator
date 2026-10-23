# Henvisninger til [IPSR] -------------------------------------------------------------
#
# [IPSR] = Pishro-Nik, Introduction to Probability, Statistics and Random Processes.
# name er bogens egen engelske betegnelse, så den kan søges frem i bogen.
# nr er afsnitsnummeret. Pensum er kapitel 1-5 undtagen 4.3 (mixed random variables).
# Numrene følger bogens afsnitsinddeling (som i onlineudgaven); ret dem her, hvis Kenans
# udgave afviger. Tomt nr giver en henvisning med kun navnet.
# Noterne (notes/*.md) har de samme henvisninger skrevet som "*[IPSR] …*".

BOOK_REFS <- list(
  maengder      = list(name = "Set operations", nr = "1.2.2"),
  aksiomer      = list(name = "Axioms of probability", nr = "1.3.2"),
  inklusion     = list(name = "Inclusion-exclusion principle", nr = "1.3.3"),
  lige          = list(name = "Finite sample spaces with equally likely outcomes", nr = "1.3.4"),
  betinget      = list(name = "Conditional probability", nr = "1.4.0"),
  kaede         = list(name = "Chain rule for conditional probability", nr = "1.4.0"),
  uafh          = list(name = "Independence", nr = "1.4.1"),
  total         = list(name = "Law of total probability", nr = "1.4.2"),
  bayes         = list(name = "Bayes' rule", nr = "1.4.3"),
  betinget_uafh = list(name = "Conditional independence", nr = "1.4.4"),
  komb_ordnet_med  = list(name = "Ordered sampling with replacement", nr = "2.1.1"),
  komb_ordnet_uden = list(name = "Ordered sampling without replacement: permutations", nr = "2.1.2"),
  komb_uordnet_uden = list(name = "Unordered sampling without replacement: combinations", nr = "2.1.3"),
  komb_uordnet_med = list(name = "Unordered sampling with replacement", nr = "2.1.4"),
  pmf           = list(name = "Probability mass function (PMF)", nr = "3.1.3"),
  uafh_sv       = list(name = "Independent random variables", nr = "3.1.4"),
  speciel_disk  = list(name = "Special distributions", nr = "3.1.5"),
  cdf           = list(name = "Cumulative distribution function (CDF)", nr = "3.2.1"),
  forventning   = list(name = "Expectation", nr = "3.2.2"),
  lotus         = list(name = "Law of the unconscious statistician (LOTUS)", nr = "3.2.3"),
  varians       = list(name = "Variance", nr = "3.2.4"),
  pdf           = list(name = "Probability density function (PDF)", nr = "4.1.1"),
  kont_forv     = list(name = "Expected value and variance", nr = "4.1.2"),
  transformation = list(name = "Functions of continuous random variables", nr = "4.1.3"),
  uniform       = list(name = "Uniform distribution", nr = "4.2.1"),
  exponential   = list(name = "Exponential distribution", nr = "4.2.2"),
  normal        = list(name = "Normal (Gaussian) distribution", nr = "4.2.3"),
  gamma         = list(name = "Gamma distribution", nr = "4.2.4"),
  simultan_pmf  = list(name = "Joint probability mass function (PMF)", nr = "5.1.1"),
  marginal_pmf  = list(name = "Marginal PMFs", nr = "5.1.1"),
  betinget_pmf  = list(name = "Conditional PMF", nr = "5.1.3"),
  uafh_disk2    = list(name = "Independent random variables", nr = "5.1.3"),
  betinget_forv = list(name = "Conditional expectation", nr = "5.1.3"),
  lotus2        = list(name = "LOTUS for two random variables", nr = "5.1.4"),
  linearitet    = list(name = "Linearity of expectation", nr = "5.1.4"),
  itereret      = list(name = "Law of iterated expectations", nr = "5.1.5"),
  total_varians = list(name = "Law of total variance", nr = "5.1.5"),
  simultan_pdf  = list(name = "Joint probability density function (PDF)", nr = "5.2.1"),
  marginal_pdf  = list(name = "Marginal PDFs", nr = "5.2.1"),
  betinget_pdf  = list(name = "Conditional PDF", nr = "5.2.3"),
  uafh_kont     = list(name = "Independent random variables", nr = "5.2.3"),
  kovarians     = list(name = "Covariance", nr = "5.3.1"),
  korrelation   = list(name = "Correlation coefficient", nr = "5.3.1"),
  varians_sum   = list(name = "Variance of a sum", nr = "5.3.1")
)

# "([IPSR] Law of total probability)" eller med nummer "([IPSR] 1.4.2 Law of total probability)"
book_ref <- function(key) {
  r <- BOOK_REFS[[key]]
  if (is.null(r)) return("")
  sprintf("([IPSR] %s)", if (nzchar(r$nr)) paste(r$nr, r$name) else r$name)
}
