# References

Checked in December 2026 against Crossref DOI records, publisher pages, arXiv and author PDFs. "Checked" means the entry's title, authors and venue were confirmed on a page that was opened; any other status is stated. Links marked *open* are free to read.

## Complexity

1. Thomas J. McCabe. "A Complexity Measure." *IEEE Transactions on Software Engineering* SE-2(4):308–320, 1976. [doi:10.1109/TSE.1976.233837](https://doi.org/10.1109/TSE.1976.233837). Checked.
2. G. Ann Campbell. "Cognitive Complexity: A new way of measuring understandability." SonarSource white paper, version 1.7, 2023 (first version 2017). [PDF, open](https://www.sonarsource.com/docs/CognitiveComplexity.pdf). Checked.
3. G. Ann Campbell. "Cognitive complexity: an overview and evaluation." *Proceedings of the 2018 International Conference on Technical Debt (TechDebt '18)*, pp. 57–58, ACM, 2018. [doi:10.1145/3194164.3194186](https://doi.org/10.1145/3194164.3194186). Checked.
4. Maurice H. Halstead. *Elements of Software Science.* Elsevier, New York, 1977. ISBN 0-444-00205-7. [Open Library](https://openlibrary.org/books/OL4535482M/Elements_of_software_science). Checked through library catalogue records, not the publisher.

## Maintainability index

5. Paul Oman, Jack Hagemeister. "Metrics for assessing a software system's maintainability." *Proceedings of the Conference on Software Maintenance 1992*, pp. 337–344, IEEE. [doi:10.1109/ICSM.1992.242525](https://doi.org/10.1109/ICSM.1992.242525). Checked.
6. Don Coleman, Dan Ash, Bruce Lowther, Paul Oman. "Using metrics to evaluate software system maintainability." *IEEE Computer* 27(8):44–49, 1994. [doi:10.1109/2.303623](https://doi.org/10.1109/2.303623) · [scanned copy, open](http://www.ecs.csun.edu/~rlingard/comp589/ColemanPaper.pdf). Checked; the formula on page 46 has `2.46` in the comment term.
7. Kurt D. Welker. "The Software Maintainability Index Revisited." *CrossTalk* 14:18–21, August 2001. [PDF, archived, open](https://web.archive.org/web/2014id_/http://www.crosstalkonline.org/storage/issue-archives/2001/200108/200108-Welker.pdf). Checked; also gives `2.46`.
8. Microsoft. "Code metrics – Maintainability index range and meaning." Visual Studio documentation. [learn.microsoft.com, open](https://learn.microsoft.com/en-us/visualstudio/code-quality/code-metrics-maintainability-index-range-and-meaning). Checked: `MAX(0, (171 − 5.2 ln V − 0.23 CC − 16.2 ln LOC) × 100 / 171)`.

Not checked: the SEI's *C4 Software Technology Reference Guide* (Foreman et al., CMU/SEI-97-HB-001, 1997), the source usually given for the `2.4` constant that jolt-metrics uses. It is cited only through secondary sources here.

## Coupling and the call graph

9. Robert C. Martin. "OO Design Quality Metrics: An Analysis of Dependencies." 1994. [PDF mirror, open](https://linux.ime.usp.br/~joaomm/mac499/arquivos/referencias/oodmetrics.pdf). Checked on the mirror; the original Object Mentor link is dead and the paper has no DOI.
10. Robert C. Martin. *Agile Software Development, Principles, Patterns, and Practices.* Prentice Hall, 2002. ISBN 0-13-597444-5. Checked through catalogue records.
11. Sallie Henry, Dennis Kafura. "Software Structure Metrics Based on Information Flow." *IEEE Transactions on Software Engineering* SE-7(5):510–518, 1981. [doi:10.1109/TSE.1981.231113](https://doi.org/10.1109/TSE.1981.231113). Checked.

## Hotspots

12. Adam Tornhill. *Your Code as a Crime Scene*, 2nd edition. Pragmatic Bookshelf, 2024. ISBN 979-8-88865-032-5. [pragprog.com](https://pragprog.com/titles/atcrime2/your-code-as-a-crime-scene-second-edition/). First edition 2015, ISBN 978-1-68050-038-7. Checked.

## Unusual changes

13. Adriano Torres, Sebastian Baltes, Christoph Treude, Markus Wagner. "Information-theoretic detection of unusual source code changes." *Empirical Software Engineering* 30, article 153, 2025. [doi:10.1007/s10664-025-10644-y](https://doi.org/10.1007/s10664-025-10644-y) · [PDF, open](https://assets.empirical-software.engineering/pdf/emse25-entropy.pdf) · [arXiv:2506.06508, open](https://arxiv.org/abs/2506.06508). Open access (CC BY). Checked on the accepted manuscript.

## Near-duplicates

14. Ming Li, Xin Chen, Xin Li, Bin Ma, Paul M. B. Vitányi. "The Similarity Metric." *IEEE Transactions on Information Theory* 50(12):3250–3264, 2004. [doi:10.1109/TIT.2004.838101](https://doi.org/10.1109/TIT.2004.838101) · [arXiv, open](https://arxiv.org/abs/cs/0111054). Checked; the NCD formula is eq. VII.1.
15. Rudi Cilibrasi, Paul M. B. Vitányi. "Clustering by Compression." *IEEE Transactions on Information Theory* 51(4):1523–1545, 2005. [doi:10.1109/TIT.2005.844059](https://doi.org/10.1109/TIT.2005.844059) · [arXiv, open](https://arxiv.org/abs/cs/0312044). Checked.
16. Andrei Z. Broder. "On the resemblance and containment of documents." *Compression and Complexity of SEQUENCES 1997*, pp. 21–29, IEEE. [doi:10.1109/SEQUEN.1997.666900](https://doi.org/10.1109/SEQUEN.1997.666900). Checked.
17. Ping Li, Art Owen, Cun-Hui Zhang. "One Permutation Hashing." *Advances in Neural Information Processing Systems 25 (NIPS 2012)*. [NeurIPS proceedings, open](https://papers.nips.cc/paper/2012/hash/eaa32c96f620053cf442ad32258076b9-Abstract.html) · long version [arXiv:1208.1259](https://arxiv.org/abs/1208.1259). Checked; no DOI, and sources disagree on the page numbers.

Clone metrics and pair search, numbered after the rest because they were added later:

35. Bin Hu, Dongjin Yu, Yijian Wu, Tianyi Hu, Yuanfang Cai. "An empirical study of code clones: Density, entropy, and patterns." *Science of Computer Programming* 242, article 103259, 2025 (online December 2024). [doi:10.1016/j.scico.2024.103259](https://doi.org/10.1016/j.scico.2024.103259) · [accepted manuscript, open](https://par.nsf.gov/servlets/purl/10590296). Checked on the manuscript.
36. Bin Hu, Lizhi Zheng, Dongjin Yu, Yijian Wu, Jie Chen, Tianyi Hu. "Code clone classification based on multi-dimension feature entropy." *Science of Computer Programming* 250, article 103419, 2026 (online 2025). [doi:10.1016/j.scico.2025.103419](https://doi.org/10.1016/j.scico.2025.103419). Checked through Crossref and the publisher's abstract as quoted in search results; the publisher page blocks automated access.
37. Roberto J. Bayardo, Yiming Ma, Ramakrishnan Srikant. "Scaling up all pairs similarity search." *Proceedings of the 16th International Conference on World Wide Web (WWW 2007)*, pp. 131–140, ACM. [doi:10.1145/1242572.1242591](https://doi.org/10.1145/1242572.1242591). Checked through Crossref.

Clone-detection baseline:

38. Chanchal K. Roy, James R. Cordy, Rainer Koschke. "Comparison and evaluation of code clone detection techniques and tools: A qualitative approach." *Science of Computer Programming* 74(7):470–495, 2009. [doi:10.1016/j.scico.2009.02.007](https://doi.org/10.1016/j.scico.2009.02.007) · [author PDF, open](https://research.cs.queensu.ca/home/cordy/Papers/RCK_SCP_Clones.pdf). Checked through Crossref and the author PDF. The sixteen editing scenarios of its Figure 2 (Types 1 to 4, on one function, `sumProd`) are ported to C#, VB and F# in `tests/DotnetMetrics.Tests/Fixtures/Clones/editing-scenarios`; `CloneBaselineTests.fs` records which of them clone detection pairs with the original.

## Abstraction opportunities

Numbered after the rest because they were added later.

39. Gordon D. Plotkin. "A Note on Inductive Generalisation." *Machine Intelligence* 5, 1970. [PDF, open](https://homepages.inf.ed.ac.uk/gdp/publications/MI5_note_ind_gen.pdf). Checked only that the author's [publications page](https://homepages.inf.ed.ac.uk/gdp/publications/) lists it with this PDF; the PDF is a scan without text, and the volume's pages, editors and publisher are not confirmed. Anti-unification: the least general pattern two terms share, the same pair of differing subterms always one variable.
40. David Cao, Rose Kunkel, Chandrakana Nandi, Max Willsey, Zachary Tatlock, Nadia Polikarpova. "babble: Learning Better Abstractions with E-Graphs and Anti-unification." *Proceedings of the ACM on Programming Languages* 7(POPL):396–424, 2023. [doi:10.1145/3571207](https://doi.org/10.1145/3571207) · [arXiv:2212.04596, open](https://arxiv.org/abs/2212.04596). Checked through Crossref and arXiv. Anti-unification of pairs over one shared graph of every definition, as jolt-metrics does; dotnet-metrics keeps the graph, and in place of an e-graph applies a fixed set of one-way rewrites as terms are built (`Canonical.fs`).
41. Matthew Bowers, Theo X. Olausson, Lionel Wong, Gabriel Grand, Joshua B. Tenenbaum, Kevin Ellis, Armando Solar-Lezama. "Top-Down Synthesis for Library Learning." *Proceedings of the ACM on Programming Languages* 7(POPL), article 41, pp. 1182–1213, 2023. [doi:10.1145/3571234](https://doi.org/10.1145/3571234) · [arXiv:2211.16605, open](https://arxiv.org/abs/2211.16605) · [code](https://github.com/mlb2251/stitch). Checked through Crossref and arXiv; the article number is from arXiv. The saving each pattern is scored by, and choosing patterns one at a time on the code the earlier ones leave.
42. Mauricio A. Hernández, Salvatore J. Stolfo. "The merge/purge problem for large databases." *Proceedings of the 1995 ACM SIGMOD International Conference on Management of Data*, pp. 127–138. [doi:10.1145/223784.223807](https://doi.org/10.1145/223784.223807). Checked through Crossref. The sorted-neighbourhood method that picks which pairs to anti-unify.
43. Miltiadis Allamanis, Charles Sutton. "Mining idioms from source code." *Proceedings of the 22nd ACM SIGSOFT International Symposium on Foundations of Software Engineering (FSE 2014)*, pp. 472–483, ACM. [doi:10.1145/2635868.2635901](https://doi.org/10.1145/2635868.2635901) · [arXiv:1404.0417, open](https://arxiv.org/abs/1404.0417). Checked through Crossref and arXiv. Idioms as tree fragments of a probabilistic tree substitution grammar fitted to the code.
44. Miltiadis Allamanis, Earl T. Barr, Christian Bird, Premkumar Devanbu, Mark Marron, Charles Sutton. "Mining Semantic Loop Idioms." *IEEE Transactions on Software Engineering* 44(7):651–668, 2018. [doi:10.1109/TSE.2018.2832048](https://doi.org/10.1109/TSE.2018.2832048) · [preprint, open](https://www.microsoft.com/en-us/research/wp-content/uploads/2016/11/coils.pdf). Checked through Crossref and the preprint's text. An idiom is worth naming when it makes the code more probable under its own grammar, not when it is frequent: frequent patterns such as `foreach (var v in c) {}` can be meaningless, and a floor under pattern size returns patterns that differ only trivially.

## Tests

18. Markos Viggiato, Dale Paas, Chris Buzon, Cor-Paul Bezemer. "Identifying Similar Test Cases That Are Specified in Natural Language." *IEEE Transactions on Software Engineering* 49(3):1027–1043, 2023. [doi:10.1109/TSE.2022.3170272](https://doi.org/10.1109/TSE.2022.3170272) · [arXiv:2110.07733, open](https://arxiv.org/abs/2110.07733). Checked. Reports an F-score of 83.47% for finding similar test cases.
19. Tamás Gergely, Gergő Balogh, Ferenc Horváth, Béla Vancsics, Árpád Beszédes, Tibor Gyimóthy. "Differences between a static and a dynamic test-to-code traceability recovery method." *Software Quality Journal* 27(2):797–822, 2019 (online 2018). [doi:10.1007/s11219-018-9430-x](https://doi.org/10.1007/s11219-018-9430-x). Checked.
20. Abdallah Qusef, Gabriele Bavota, Rocco Oliveto, Andrea De Lucia, David Binkley. "SCOTCH: Test-to-code traceability using slicing and conceptual coupling." *27th IEEE International Conference on Software Maintenance (ICSM 2011)*, pp. 63–72. [doi:10.1109/ICSM.2011.6080773](https://doi.org/10.1109/ICSM.2011.6080773). Checked; title corrected from the earlier list.
21. Vipindeep Vangala, Jacek Czerwonka, Phani Talluri. "Test case comparison and clustering using program profiles and static execution." *ESEC/FSE 2009*, pp. 293–294, ACM. [doi:10.1145/1595696.1595748](https://doi.org/10.1145/1595696.1595748) · [PDF, open](https://www.microsoft.com/en-us/research/wp-content/uploads/2009/01/Test_Suite_Clustering_MS_paper.pdf). Checked. Two pages; the tool is SPIRiT, which flags 10–20% of tests as redundant at about 70% accuracy.
22. August Shi, Alex Gyori, Suleman Mahmood, Peiyuan Zhao, Darko Marinov. "Evaluating Test-Suite Reduction in Real Software Evolution." *ISSTA 2018*, pp. 84–94, ACM. [doi:10.1145/3213846.3213875](https://doi.org/10.1145/3213846.3213875) · [PDF, open](https://mir.cs.illinois.edu/gyori/pubs/issta18.pdf). Checked. Replays 1,478 failed builds from 32 projects.
23. August Shi, Alex Gyori, Milos Gligoric, Andrey Zaytsev, Darko Marinov. "Balancing trade-offs in test-suite reduction." *FSE 2014*, pp. 246–256, ACM. [doi:10.1145/2635868.2635921](https://doi.org/10.1145/2635868.2635921) · [PDF, open](https://mir.cs.illinois.edu/gyori/pubs/fse14reduction.pdf). Checked.
24. August Shi. "Improving Regression Testing Efficiency and Reliability via Test-Suite Transformations." PhD dissertation, University of Illinois at Urbana-Champaign, 2020. [PDF, open](https://mir.cs.illinois.edu/marinov/publications/Shi20PhD.pdf) · [hdl:2142/108492](http://hdl.handle.net/2142/108492). Checked on the PDF; the repository page blocks automated access.
25. Shin Yoo, Mark Harman. "Regression testing minimization, selection and prioritization: a survey." *Software Testing, Verification and Reliability* 22(2):67–120, 2012. [doi:10.1002/stvr.430](https://doi.org/10.1002/stvr.430) · [preprint, open](https://www.cse.chalmers.se/~feldt/advice/yoo_2010_regression_testing_survey.pdf). Checked; the open copy is a preprint, not the published text.

## Background

26. Atif Memon, Zebao Gao, Bao Nguyen, Sanjeev Dhanda, Eric Nickell, Rob Siemborski, John Micco. "Taming Google-scale continuous testing." *ICSE-SEIP 2017*, pp. 233–242. [doi:10.1109/ICSE-SEIP.2017.16](https://doi.org/10.1109/ICSE-SEIP.2017.16). Checked.
27. Mateusz Machalica, Alex Samylkin, Meredith Porth, Satish Chandra. "Predictive Test Selection." *ICSE-SEIP 2019*, pp. 91–100. [doi:10.1109/ICSE-SEIP.2019.00018](https://doi.org/10.1109/ICSE-SEIP.2019.00018) · [arXiv:1810.05286, open](https://arxiv.org/abs/1810.05286). Checked.
28. Owain Parry, Gregory M. Kapfhammer, Michael Hilton, Phil McMinn. "A Survey of Flaky Tests." *ACM Transactions on Software Engineering and Methodology* 31(1), article 17, 2021. [doi:10.1145/3476105](https://doi.org/10.1145/3476105) · [PDF, open](https://o-parry.github.io/papers/2021a.pdf). Checked.

## Ontology

29. Érica Ferreira de Souza, Ricardo de Almeida Falbo, Nandamudi Lankalapalli Vijaykumar. "ROoST: Reference Ontology on Software Testing." *Applied Ontology* 12(1):59–90, 2017. [doi:10.3233/AO-170177](https://doi.org/10.3233/AO-170177). Checked.
30. Érica Ferreira de Souza, Ricardo de Almeida Falbo, Nandamudi Lankalapalli Vijaykumar. "Using Ontology Patterns for Building a Reference Software Testing Ontology." *EDOCW 2013*, pp. 21–30, IEEE. [doi:10.1109/EDOCW.2013.10](https://doi.org/10.1109/EDOCW.2013.10). Checked.
31. Guido Tebes, Denis Peppino, Pablo Becker, Gerardo Matturro, Martín Solari, Luis Olsina. "Analyzing and documenting the systematic review results of software testing ontologies." *Information and Software Technology* 123, article 106298, 2020. [doi:10.1016/j.infsof.2020.106298](https://doi.org/10.1016/j.infsof.2020.106298). Checked.
32. Guido Tebes, Luis Olsina, Denis Peppino, Pablo Becker. "Specifying and Analyzing a Software Testing Ontology at the Top-Domain Ontological Level." *Journal of Computer Science & Technology* 21(2), article e12, 2021. [doi:10.24215/16666038.21.e12](https://doi.org/10.24215/16666038.21.e12). Checked through Crossref; the journal and repository pages block automated access.
33. Ina K. Schieferdecker. "Navigating the growing field of research on AI for software testing: the taxonomy for AI-augmented software testing and an ontology-driven literature survey." *FMICS 2025*, LNCS, pp. 3–20, Springer. [doi:10.1007/978-3-032-00942-5_1](https://doi.org/10.1007/978-3-032-00942-5_1) · [arXiv:2506.14640, open](https://arxiv.org/abs/2506.14640). Checked.
34. Muhammad Hasnain, Imran Ghani, Muhammad Fermi Pasha, Seung-Ryul Jeong. "Ontology-Based Regression Testing: A Systematic Literature Review." *Applied Sciences* 11(20):9709, 2021. [doi:10.3390/app11209709](https://doi.org/10.3390/app11209709). Checked through Crossref; the publisher page blocks automated access.

## Tools

- philips-software/roslyn-analyzers. [github.com/philips-software/roslyn-analyzers](https://github.com/philips-software/roslyn-analyzers), MIT, Copyright 2019 Koninklijke Philips N.V. Roslyn analyzers for C#, mostly checks on MSTest tests and maintainability. dotnet-metrics takes the ideas of these rules, re-implemented on syntax alone and for C#, F# and VB; no code is copied:
  - [PH2003](https://github.com/philips-software/roslyn-analyzers/blob/main/Documentation/Diagnostics/PH2003.md) assert argument order, PH2055 and PH2056 assertions on literal true or false: `assert-argument-order`, `vacuous-assertion`.
  - PH2013 avoid Ignore: skipped tests in the inventory, `skipped-without-reason`.
  - PH2050 empty test methods: `empty-test`.
  - PH2012 tests need a timeout: the inventory's `timeout_ms`.
  - PH2020 avoid Thread.Sleep: `sleep-in-test`.
  - PH2091 throw with the inner exception: `throw-without-inner`.
  - PH2132 remove commented-out code: `commented-out-code`.
  - PH2092 limit condition complexity: `complex-condition`.

  Checked: repository, licence and rule list, December 2026.

- jscpd. [github.com/kucherenko/jscpd](https://github.com/kucherenko/jscpd), MIT, Copyright 2013-2024 Andrey Kucherenko. A copy/paste detector for many languages. Its C#, F# and VB fixtures are copied unchanged, with its licence, from commit [`40b7c43`](https://github.com/kucherenko/jscpd/tree/40b7c439dc3d00e10a3e1d38dc2bd0079b1b64bd/fixtures) into `tests/DotnetMetrics.Tests/Fixtures/Clones/jscpd`, as part of the clone-detection baseline.

  Checked: repository, licence and fixtures, December 2026.

## Lineage

- jolt-metrics. [github.com/jlt-commons/jolt-metrics](https://github.com/jlt-commons/jolt-metrics), EPL-2.0. The tool this one is ported from. Checked.
