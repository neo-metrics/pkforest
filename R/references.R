## Registry of the sources pkforest relies on. Quotes are verbatim; `page`
## says where the statement is, and `checked` says what was read.

.pk_refs <- function() {
  r <- function(key, citation, page, quote, used_for, checked) {
    data.frame(key = key, citation = citation, page = page, quote = quote,
               used_for = used_for, checked = checked,
               stringsAsFactors = FALSE)
  }
  smith <- "Smith, N. R., Keller, L. A., Feinberg, R. A., & Liu, C. (2027). Few and different: Detecting examinees with preknowledge using extended isolation forests. Applied Psychological Measurement, 51(1), 23-42. doi:10.1177/01466216251320403 (first published online 20 February 2025)"
  rbind(
    r("smith2027", smith, "abstract",
      "this paper attempts to use response behavior to identify item preknowledge without knowledge of which items may or may not have been compromised.",
      "The task: detection when the compromised items are unknown.",
      "Abstract on PubMed (PMID 39989924). Volume, issue and pages (51(1), 23-42, January 2027) from PubMed; online date 20 February 2025 from the SAGE page. The SAGE copy that could be read still showed the article as OnlineFirst, so check the issue details on the journal page."),
    r("smith2027", "Smith et al. (2027), see above.", "abstract",
      "we investigate the utility of an unsupervised machine learning algorithm, extended isolation forest (EIF), to detect EWPs.",
      "The isolation forest learner (method = \"isolation\" and the first stage of \"self-training\").",
      "Abstract on PubMed."),
    r("smith2027", "Smith et al. (2027), see above.",
      "Methods, Anomaly Detection Algorithm (HTML copy has no page numbers)",
      "the anomaly cutoff score that maximizes the F1 score at a given contamination level",
      "Why pkforest needs another cutoff: the F1 score and the Youden index can only be computed when the cheaters are known.",
      "PMC HTML copy (PMC11843570), read through a fetch tool."),
    r("smith2027", "Smith et al. (2027), see above.",
      "Discussion, Limitations and Future Directions",
      "Results may not generalize to shorter exam lengths;",
      "Reason to study 20-item tests in the simulation.",
      "PMC HTML copy."),
    r("zopluoglu2019",
      "Zopluoglu, C. (2019). Detecting examinees with item preknowledge in large-scale testing using extreme gradient boosting (XGBoost). Educational and Psychological Measurement, 79(5), 931-961. doi:10.1177/0013164419839439",
      "p. 931 (abstract)",
      "the classification performance of XGBoost was reasonably good when the response time information and item responses were both taken into account.",
      "Use of responses and response times together; example of a supervised learner trained on known cheaters.",
      "Abstract on PubMed (PMID 31488920)."),
    r("zhou2022",
      "Zhou, T., & Jiao, H. (2022). Exploration of the stacking ensemble machine learning algorithm for cheating detection in large-scale assessment. Educational and Psychological Measurement, 83(4), 831-854. doi:10.1177/00131644221117193",
      "Method, Data (HTML copy has no page numbers)",
      "As only 46 out of 1,636 examinees were flagged, the cheater class has a very low proportion, 2.81% of the total sample.",
      "The label problem: few and uncertain labels for supervised learners.",
      "PMC HTML copy (PMC10311957), read through a fetch tool."),
    r("pan2022",
      "Pan, Y. (2022). Detecting item preknowledge using machine learning techniques [Doctoral dissertation, University of Wisconsin-Madison].",
      "p. 52",
      "since I do not assume any prior information about compromise status, there is no labeled data yet in the first iteration.",
      "Self-training from no labels, the idea behind method = \"self-training\".",
      "Dissertation PDF on the UW-Madison library site; page taken from the page markers in the extracted text."),
    r("pan2022", "Pan (2022), see above.", "p. 29",
      "the source codes are available upon request.",
      "Gap: no public implementation.",
      "Same PDF."),
    r("aberrance",
      "Gorney, K., & Deng, J. (2025). aberrance: Detect aberrant behavior in test data (R package version 0.3.0). https://CRAN.R-project.org/package=aberrance",
      "reference manual, p. 15 (detect_pk)",
      "Detect preknowledge under the assumption that the set of compromised items is known.",
      "Gap: the existing R tool needs the compromised items; pkforest does not.",
      "CRAN reference manual for version 0.3.0 (aberrance.pdf, p. 15); authors (Kylie Gorney, Jiayi Deng) and date 2025-08-20 from the CRAN package page."),
    r("liu2008",
      "Liu, F. T., Ting, K. M., & Zhou, Z.-H. (2008). Isolation forest. In Proceedings of the Eighth IEEE International Conference on Data Mining (pp. 413-422). doi:10.1109/ICDM.2008.17",
      "Section 1 (copy read has no page numbers)",
      "In other words, anomalies are 'few and different', which make them more susceptible to isolation than normal points.",
      "Isolation idea; path-length normalization c(n).",
      "Academia.edu copy (OCR). Pages and DOI not checked against the IEEE version."),
    r("liu2008", "Liu et al. (2008), see above.", "Section 4 (no page numbers in copy)",
      "setting \u03c8 to 2^8 or 256 generally provides enough details to perform anomaly detection across a wide range of data.",
      "Subsample size; pkforest uses 64 after its own simulations.",
      "Same copy; '2^8' shown as '28' in the OCR."),
    r("hariri2021",
      "Hariri, S., Carrasco Kind, M., & Brunner, R. J. (2021). Extended isolation forest. IEEE Transactions on Knowledge and Data Engineering, 33(4), 1479-1489. doi:10.1109/TKDE.2019.2947676",
      "abstract (arXiv:1811.02141)",
      "Second, which is the preferred way, is to allow the slicing of the data to use hyperplanes with random slopes.",
      "Random-hyperplane splits in eif().",
      "arXiv PDF. Journal volume, pages and DOI not checked here."),
    r("hariri2021", "Hariri et al. (2021), see above.", "Section 3.4 (arXiv)",
      "This case is identically equivalent to the standard Isolation Forest algorithm.",
      "extension_level = 0 equals the original isolation forest.",
      "arXiv PDF."),
    r("vanderlinden2006",
      "van der Linden, W. J. (2006). A lognormal model for response times on test items. Journal of Educational and Behavioral Statistics, 31(2), 181-204. doi:10.3102/10769986031002181",
      "not read; model as restated in van der Linden (2005, p. 11)",
      "The density in (11) implies a normal distribution of ln tij with mean \u03b2i \u2013 \u03c4j and variance \u03b1i^-2",
      "Response-time model and residuals.",
      "Quote from LSAC Research Report 05-02 (van der Linden, 2005, p. 11), which cites the 2006 article; superscript restored from the density. The 2006 article itself and its DOI were not read."),
    r("chernozhukov2018",
      "Chernozhukov, V., Chetverikov, D., Demirer, M., Duflo, E., Hansen, C., Newey, W., & Robins, J. (2018). Double/debiased machine learning for treatment and structural parameters. The Econometrics Journal, 21(1), C1-C68. doi:10.1111/ectj.12097",
      "abstract (arXiv:1608.00060)",
      "In order to avoid overfitting, our construction also makes use of the K-fold sample splitting, which we call cross-fitting.",
      "Cross-fitting of the item weights.",
      "arXiv abstract page (title there: '... Treatment and Causal Parameters'). Journal details not checked here."),
    r("benjamini1995",
      "Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. Journal of the Royal Statistical Society: Series B, 57(1), 289-300.",
      "not read", "",
      "Default adjustment (adjust = \"BH\", via stats::p.adjust).",
      "Not read for this package; cited for the method stats::p.adjust implements."),
    r("wright2017",
      "Wright, M. N., & Ziegler, A. (2017). ranger: A fast implementation of random forests for high dimensional data in C++ and R. Journal of Statistical Software, 77(1), 1-17. doi:10.18637/jss.v077.i01",
      "citation(\"ranger\")", "",
      "Random forest of method = \"supervised\".",
      "From citation(\"ranger\")."))
}

#' Sources behind pkforest
#'
#' Lists the sources the package relies on, with where each statement is,
#' the original wording and what was read to check it.
#'
#' @param key Optional source keys to keep.
#' @return A data frame with columns `key`, `citation`, `page`, `quote`,
#'   `used_for` and `checked`.
#' @examples
#' pk_references("smith2027")[, c("page", "quote")]
#' @export
pk_references <- function(key = NULL) {
  r <- .pk_refs()
  if (!is.null(key)) r <- r[r$key %in% key, ]
  rownames(r) <- NULL
  r
}
