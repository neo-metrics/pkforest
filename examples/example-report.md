# Item preknowledge report (pkforest)

## Data and settings

- Examinees: 1000; items: 40.
- Model: two-parameter logistic for the responses and the lognormal model for log response times (van der Linden, 2006). For each examinee and item, the fast-correct index is the accuracy residual minus the standardized log-time residual, divided by the square root of 2: large values mean faster and more accurate than the model predicts.
- Learner: an isolation forest (Liu et al., 2008) gave starting scores; then, for 3 rounds, the top   10% of examinees served as pseudo-labels, each item got a weight from how much faster and more accurate those examinees were on it, and each examinee was rescored as the weighted sum of their fast-correct indices. Weights came from the other 4 folds (cross-fitting; Chernozhukov et al., 2018), so no examinee scored themselves. This follows the self-training idea of Pan (2022, p. 52), who notes that "there is no labeled data yet in the first iteration."
- Cutoff: 10 data sets without preknowledge were simulated from the fitted model (examinees at their own estimates, model refitted to each), scored the same way, and every examinee got an empirical p-value against those null scores; p-values were BH-adjusted and examinees with adjusted p <= 0.05 were flagged.
- Purification: item parameters were re-estimated without the 85 examinees flagged in a first pass.
- Run time: 2 s.

## Flagged examinees

94 examinees were flagged.

| Examinee | Score | p | Adjusted p |
|---|---|---|---|
| 14 |    5 | 0.0005 | 0.00694 |
| 28 | 6.25 | 0.0005 | 0.00694 |
| 31 | 3.51 | 0.0005 | 0.00694 |
| 64 | 5.18 | 0.0005 | 0.00694 |
| 81 | 6.52 | 0.0005 | 0.00694 |
| 92 | 5.38 | 0.0005 | 0.00694 |
| 101 | 3.77 | 0.0005 | 0.00694 |
| 107 | 3.52 | 0.0005 | 0.00694 |
| 113 | 4.82 | 0.0005 | 0.00694 |
| 120 |  4.6 | 0.0005 | 0.00694 |
| 129 | 4.54 | 0.0005 | 0.00694 |
| 137 | 4.32 | 0.0005 | 0.00694 |
| 159 | 4.32 | 0.0005 | 0.00694 |
| 205 | 4.94 | 0.0005 | 0.00694 |
| 206 | 6.33 | 0.0005 | 0.00694 |
| 208 | 3.77 | 0.0005 | 0.00694 |
| 212 | 3.83 | 0.0005 | 0.00694 |
| 219 | 7.64 | 0.0005 | 0.00694 |
| 221 | 6.44 | 0.0005 | 0.00694 |
| 229 | 4.99 | 0.0005 | 0.00694 |

(74 more in `$table`.)

## Suspected items

Items ranked by the contrast (Welch t) in the fast-correct index between flagged examinees and the rest. This ranking is descriptive: it has no significance test of its own.

| Item | Mean fc, flagged | Mean fc, others | t |
|---|---|---|---|
| item10 | 1.97 | -0.0144 | 20.9 |
| item03 |  1.7 | -0.0149 | 17.1 |
| item01 | 1.16 | -0.0101 | 13.6 |
| item04 | 1.49 | -0.0163 | 12.9 |
| item08 | 1.34 | -0.00942 | 12.9 |
| item09 | 1.11 | -0.0106 | 12.8 |
| item07 | 1.26 | 0.00465 | 12.5 |
| item05 | 0.981 | -0.013 | 11.2 |
| item02 | 1.18 | -0.00771 | 11.1 |
| item06 |    1 | -0.00622 | 9.89 |

## Limits

- A flag is statistical evidence that responses were faster and more accurate than the model predicts on a set of items. It is not proof of misconduct and should lead to review, not to a sanction on its own.
- The cutoff is only as good as the model: if the 2PL or the lognormal model fits the real data poorly, the null may be too clean and the false positive rate may exceed alpha.
- Smith et al. (2027) chose their cutoff from "the anomaly cutoff score that maximizes the F1 score at a given contamination level", which needs known cheaters; pkforest's null-based cutoff does not, but it has only been studied in the package's own simulations.

## Sources

- Smith, N. R., Keller, L. A., Feinberg, R. A., & Liu, C. (2027). Few and different: Detecting examinees with preknowledge using extended isolation forests. Applied Psychological Measurement, 51(1), 23-42. doi:10.1177/01466216251320403 (first published online 20 February 2025)
    - abstract: "this paper attempts to use response behavior to identify item preknowledge without knowledge of which items may or may not have been compromised." (checked: Abstract on PubMed (PMID 39989924). Volume, issue and pages (51(1), 23-42, January 2027) from PubMed; online date 20 February 2025 from the SAGE page. The SAGE copy that could be read still showed the article as OnlineFirst, so check the issue details on the journal page.)
    - abstract: "we investigate the utility of an unsupervised machine learning algorithm, extended isolation forest (EIF), to detect EWPs." (checked: Abstract on PubMed.)
    - Methods, Anomaly Detection Algorithm (HTML copy has no page numbers): "the anomaly cutoff score that maximizes the F1 score at a given contamination level" (checked: PMC HTML copy (PMC11843570), read through a fetch tool.)
    - Discussion, Limitations and Future Directions: "Results may not generalize to shorter exam lengths;" (checked: PMC HTML copy.)
- Zopluoglu, C. (2019). Detecting examinees with item preknowledge in large-scale testing using extreme gradient boosting (XGBoost). Educational and Psychological Measurement, 79(5), 931-961. doi:10.1177/0013164419839439
    - p. 931 (abstract): "the classification performance of XGBoost was reasonably good when the response time information and item responses were both taken into account." (checked: Abstract on PubMed (PMID 31488920).)
- Zhou, T., & Jiao, H. (2022). Exploration of the stacking ensemble machine learning algorithm for cheating detection in large-scale assessment. Educational and Psychological Measurement, 83(4), 831-854. doi:10.1177/00131644221117193
    - Method, Data (HTML copy has no page numbers): "As only 46 out of 1,636 examinees were flagged, the cheater class has a very low proportion, 2.81% of the total sample." (checked: PMC HTML copy (PMC10311957), read through a fetch tool.)
- Pan, Y. (2022). Detecting item preknowledge using machine learning techniques [Doctoral dissertation, University of Wisconsin-Madison].
    - p. 52: "since I do not assume any prior information about compromise status, there is no labeled data yet in the first iteration." (checked: Dissertation PDF on the UW-Madison library site; page taken from the page markers in the extracted text.)
    - p. 29: "the source codes are available upon request." (checked: Same PDF.)
- Gorney, K., & Deng, J. (2025). aberrance: Detect aberrant behavior in test data (R package version 0.3.0). https://CRAN.R-project.org/package=aberrance
    - reference manual, p. 15 (detect_pk): "Detect preknowledge under the assumption that the set of compromised items is known." (checked: CRAN reference manual for version 0.3.0 (aberrance.pdf, p. 15); authors (Kylie Gorney, Jiayi Deng) and date 2025-08-20 from the CRAN package page.)
- Liu, F. T., Ting, K. M., & Zhou, Z.-H. (2008). Isolation forest. In Proceedings of the Eighth IEEE International Conference on Data Mining (pp. 413-422). doi:10.1109/ICDM.2008.17
    - Section 1 (copy read has no page numbers): "In other words, anomalies are 'few and different', which make them more susceptible to isolation than normal points." (checked: Academia.edu copy (OCR). Pages and DOI not checked against the IEEE version.)
    - Section 4 (no page numbers in copy): "setting <U+03C8> to 2^8 or 256 generally provides enough details to perform anomaly detection across a wide range of data." (checked: Same copy; '2^8' shown as '28' in the OCR.)
- Hariri, S., Carrasco Kind, M., & Brunner, R. J. (2021). Extended isolation forest. IEEE Transactions on Knowledge and Data Engineering, 33(4), 1479-1489. doi:10.1109/TKDE.2019.2947676
    - abstract (arXiv:1811.02141): "Second, which is the preferred way, is to allow the slicing of the data to use hyperplanes with random slopes." (checked: arXiv PDF. Journal volume, pages and DOI not checked here.)
    - Section 3.4 (arXiv): "This case is identically equivalent to the standard Isolation Forest algorithm." (checked: arXiv PDF.)
- van der Linden, W. J. (2006). A lognormal model for response times on test items. Journal of Educational and Behavioral Statistics, 31(2), 181-204. doi:10.3102/10769986031002181
    - not read; model as restated in van der Linden (2005, p. 11): "The density in (11) implies a normal distribution of ln tij with mean <U+03B2>i <U+2013> <U+03C4>j and variance <U+03B1>i^-2" (checked: Quote from LSAC Research Report 05-02 (van der Linden, 2005, p. 11), which cites the 2006 article; superscript restored from the density. The 2006 article itself and its DOI were not read.)
- Chernozhukov, V., Chetverikov, D., Demirer, M., Duflo, E., Hansen, C., Newey, W., & Robins, J. (2018). Double/debiased machine learning for treatment and structural parameters. The Econometrics Journal, 21(1), C1-C68. doi:10.1111/ectj.12097
    - abstract (arXiv:1608.00060): "In order to avoid overfitting, our construction also makes use of the K-fold sample splitting, which we call cross-fitting." (checked: arXiv abstract page (title there: '... Treatment and Causal Parameters'). Journal details not checked here.)
- Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. Journal of the Royal Statistical Society: Series B, 57(1), 289-300.
- Wright, M. N., & Ziegler, A. (2017). ranger: A fast implementation of random forests for high dimensional data in C++ and R. Journal of Statistical Software, 77(1), 1-17. doi:10.18637/jss.v077.i01
