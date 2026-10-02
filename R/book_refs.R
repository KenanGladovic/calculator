# Henvisninger til bogen (Pishro-Nik, Introduction to Probability, Statistics and Random Processes) ---
#
# Bogens engelske navn og afsnitsnummer, så mellemregningerne kan slås op i bogen.
# Afsnitsnumrene følger onlineudgaven (probabilitycourse.com) og er IKKE tjekket mod
# Kenans udgave endnu. Ret dem her; de bruges i mellemregningerne via book_ref().
# Noterne (notes/*.md) har de samme henvisninger skrevet direkte i teksten.

BOOK_REFS <- list(
  maengder     = list(name = "set operations, De Morgan's law", sec = "1.2.2"),
  aksiomer     = list(name = "axioms of probability", sec = "1.3.2"),
  inklusion    = list(name = "inclusion-exclusion principle", sec = "1.3.3"),
  lige         = list(name = "finite sample spaces with equally likely outcomes", sec = "1.3.4"),
  betinget     = list(name = "conditional probability", sec = "1.4.0"),
  kaede        = list(name = "chain rule for conditional probability", sec = "1.4.0"),
  uafh         = list(name = "independence", sec = "1.4.1"),
  total        = list(name = "law of total probability", sec = "1.4.2"),
  bayes        = list(name = "Bayes' rule", sec = "1.4.3"),
  betinget_uafh = list(name = "conditional independence", sec = "1.4.4")
)

# "(bogen: law of total probability, 1.4.2)"
book_ref <- function(key) {
  r <- BOOK_REFS[[key]]
  if (is.null(r)) return("")
  sprintf("(bogen: %s, %s)", r$name, r$sec)
}
