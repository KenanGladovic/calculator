# Henvisninger til [IPSR] -------------------------------------------------------------
#
# [IPSR] = Pishro-Nik, Introduction to Probability, Statistics and Random Processes.
# name er bogens egen engelske betegnelse, så den kan søges frem i bogen.
# nr er definitions-/afsnitsnummeret. Det står kun, når det er tjekket mod Kenans pensum;
# indtil da er det tomt, og henvisningen viser kun navnet. Numrene skrives ind her.
# Noterne (notes/*.md) har de samme henvisninger skrevet som "*[IPSR] …*".

BOOK_REFS <- list(
  maengder      = list(name = "Review of set theory", nr = ""),
  aksiomer      = list(name = "Axioms of probability", nr = ""),
  inklusion     = list(name = "Inclusion-exclusion principle", nr = ""),
  lige          = list(name = "Finite sample spaces with equally likely outcomes", nr = ""),
  betinget      = list(name = "Conditional probability", nr = ""),
  kaede         = list(name = "Chain rule for conditional probability", nr = ""),
  uafh          = list(name = "Independence", nr = ""),
  total         = list(name = "Law of total probability", nr = ""),
  bayes         = list(name = "Bayes' rule", nr = ""),
  betinget_uafh = list(name = "Conditional independence", nr = "")
)

# "([IPSR] Law of total probability)" eller med nummer "([IPSR] 1.4.2 Law of total probability)"
book_ref <- function(key) {
  r <- BOOK_REFS[[key]]
  if (is.null(r)) return("")
  sprintf("([IPSR] %s)", if (nzchar(r$nr)) paste(r$nr, r$name) else r$name)
}
