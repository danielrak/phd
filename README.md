# Age, peers and maths revision: what drives school results in La Réunion?

**PhD thesis in economics, Université de La Réunion, 2022.** Three causal studies on the determinants of school and university performance, written and computed entirely in R.

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![R Markdown](https://img.shields.io/badge/R%20Markdown-thesis%20source-75AADB)
![Methods](https://img.shields.io/badge/methods-RDD%20%C2%B7%20IV%20%C2%B7%20control%20function%20%C2%B7%20peer%20effects-555555)
![Data](https://img.shields.io/badge/individual%20data-not%20included-lightgrey)

📄 [Read the thesis (PDF, in French)](these_Daniel_Rakotomalala_2022.pdf) · 🔗 [theses.fr record](https://theses.fr/2022LARE0044)

*Essais sur des déterminants de performances scolaires et universitaires à La Réunion*. Supervised by Yves Croissant, co-supervised by Jeannot Ramiaramanana. Defended on 12 December 2022 before Habiba Djebbari and Yannick L'Horty (referees), Liliane Bonnal and Nicolas Moreau (chair).

---

## At a glance

| | Question | Data | Method | Main finding |
|---|---|---|---|---|
| **1. Age** | Does being older at the test raise scores? | All pupils: national tests at the end of primary school (CM2) and lower secondary exam (DNB) | Control function, regression discontinuity at the 1 January cutoff | One more year at the test: about +0.3 SD at the end of primary school, fading by the end of lower secondary |
| **2. Peers** | Do stronger classmates raise a pupil's results? | Lower secondary exam linked to classmates' primary school scores | Reduced form à la Sojourner (2013), school fixed effects, sample restrictions against ability tracking | One SD of classmates' prior level: about +0.2 SD; the weakest pupils do not benefit |
| **3. Maths platform** | Does an online maths revision platform help first-year students? | 306 volunteer students, platform logs, first-semester grades | Encouragement design, instrumental variables, Tobit | Little use, no effect on exams, gains on coursework grades only |

---

## Chapter 1. Age at the test

Children born in January sit the same tests as children born in December of the same year, almost a year younger. The chapter measures what that gap does to scores, using the exact date of birth.

![Age at the test and total score around the 1 January 2000 cutoff](images/ch1_age_discontinuity.png)

*Mean age at the test (top) and total score (bottom) by 6-day intervals of birth date, pupils born in 1999 and 2000. The dashed line is the 1 January cutoff. Source: CM2 files (2009 to 2012), Figure 1.4 of the thesis.*

- With the control function approach, one more year at the test gives about **0.3 standard deviation** more at the end of primary school. The effect is stronger for girls and for pupils from very advantaged families.
- Regression discontinuity estimates are larger, **0.5 to 0.7 SD**, and robust.
- At the end of lower secondary school the effect is smaller but still significant.
- Holding absolute age fixed, being among the **youngest in the class** is an advantage.

## Chapter 2. Peer effects

Classmates at the end of lower secondary school are linked to their own scores in primary school, which gives a measure of the class's initial level that the class itself cannot have caused.

![Heterogeneous peer effects by quintile of the pupil's own initial level](images/ch2_peer_effects.png)

*Estimated effect of classmates' initial level, by quintile of the pupil's own initial level (Q1 lowest), for the written exams overall, French and mathematics. Panel B adds potentially endogenous controls. 95% confidence intervals from robust standard errors. Source: DNB files (2014 to 2016), CM2 files (2010 to 2012), CONSTAT files (2013 to 2016), Figure 2.1 of the thesis.*

- One standard deviation more in classmates' initial level brings about **0.2 SD** more at the end of lower secondary school.
- The **weakest pupils gain nothing** from stronger peers. The strongest peers help average and strong pupils.
- Peers' contemporaneous behaviour has strong positive effects, larger in mathematics. Targeting part of a class could spill over to the rest.

## Chapter 3. An online maths revision platform

Before the 2020 academic year, the 1,142 new students of the first-year Economics and Management and AES programmes were invited to use *J'ai 20 en maths*, an online platform to revise high-school maths. 306 volunteered and 260 registered. Of the volunteers, 144 were drawn at random to receive four encouragement emails about ten days apart, and 162 received none.

![Use of the platform by participants](images/ch3_platform_use.png)

*Distribution of connections, videos watched in full, videos and exercises per participant. Source: J'ai 20 en maths platform, interested new students (N = 306), Figure 3.1 of the thesis.*

- The platform was barely used: only **12%** watched at least one video to the end.
- Encouraged students used it significantly more. Using the platform raised **coursework (TD) grades** but not **exam grades**.
- The pattern points to strategic behaviour by a small group of motivated students. Better implementation, such as a longer access period, could produce positive effects.

---

## Repository map

```
.
├── these_Daniel_Rakotomalala_2022.pdf     the thesis
├── 00_fonctions/                           documentation of the helper functions
├── Chapitre 1 & 2 (basés sur les mêmes données)/
│   ├── 01_construction/                    stacking, linking and preparing the Rectorat files
│   └── 04_resultats/
│       ├── 41_age/                         chapter 1 estimations (207 scripts)
│       └── 42_pe/                          chapter 2 estimations (420 scripts), seminar and conference slides
├── Chapitre 3/
│   ├── 01_v2_construction_def/             data construction and linking
│   └── 02_resultats/                       chapter 3 estimations (IV, Tobit, Heckman, robustness)
├── Rédaction/                              R Markdown sources of the thesis, LaTeX template, bibliography,
│                                           public data for the general introduction (OECD, World Bank, Eurostat, INSEE)
└── images/                                 figures used in this README
```

Each results folder holds the scripts of one family of specifications. Short notes (`LISEZ-MOI.txt`) explain the choices made along the way.

## How it was built

- **R throughout:** data construction, estimation, tables and figures. The most used packages are tidyverse, plm, lmtest, AER, ivpack, fixest, texreg and sampleSelection.
- **R Markdown to PDF:** `Rédaction/000.Rmd` assembles one child document per chapter and appendix, rendered through pandoc and LaTeX.
- **One script per specification**, so each result can be traced back to the script that produced it.

## Data

The individual data come from the Rectorat de La Réunion (national tests, exams, class composition) and from the university and the platform (Parcoursup, first-semester grades, platform logs). They are confidential and **not included**. Saved estimation objects are excluded too, because R model objects keep a copy of the data they were fitted on. The scripts point to the original local paths and cannot run without the data. They document how each result was produced.

Only public aggregate statistics used in the general introduction are included.

## Funding

This thesis received financial support from the Région Réunion and the European Union (European Regional Development Fund), under the INTERREG V 2014-2020 operational programme.

## Author

**Daniel Rakotomalala**, data scientist, PhD in economics. [GitHub](https://github.com/danielrak) · [LinkedIn](https://www.linkedin.com/in/danielrakotomalala) · [ORCID](https://orcid.org/0000-0003-1260-1084)
