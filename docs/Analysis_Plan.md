# Analysis Plan

Wives and husbands in the same household: household income, meal affordability, body mass index and food consumption frequency in three national surveys of Türkiye, 2022–2025

Date: 23 December 2026. Version 1.0; amended on 23 December 2026 (version 1.1, Amendments 1–5; version 1.2, Amendment 6) and on 24 December 2026 (version 1.3, Amendment 7; version 1.4, Amendment 8; version 1.5, Amendment 9); see "Amendments".

This plan was written and dated before any model was fitted with the definitions of this plan (the exploratory analysis described in Section 1 had fitted models to the same surveys). Up to this date only counts, proportions and weighted means were computed with these definitions (sample flows, data checks and the verification of the counts listed in the analysis instructions). Every later change to this plan is added to the dated list under "Amendments" at the end; entries are never deleted, and the wording that an amendment replaces is quoted there.

## 1. Status of the questions

The research questions, the primary model and several of the analyses below were formulated after an exploratory analysis of the same data (GYKA 2025, TSA 2022, TYPA 2023 and TÇA 2022), carried out in two rounds on 23 December 2026. Its slopes, shares and turning points were seen before this plan was written. For this reason no directional hypothesis is stated. The study asks five research questions and reports estimates with intervals. Exploratory figures are used only to compare direction and size with the final analysis; they are not a criterion for any decision in this plan.

## 2. Data

| Survey | Year | Unit of analysis | Age coverage | Who reported height and weight | Income measure | Weight |
|---|---|---|---|---|---|---|
| Income and Living Conditions Survey (GYKA) | 2025 | couples; adults | members aged 15 years or older interviewed individually | not recorded | annual equivalized disposable household income (HG110 divided by the modified OECD scale), income reference year 2024 | couples: household weight HB040; adults: person weight FB030 |
| Türkiye Health Survey (TSA) | 2022 | couples; adults; sister–brother pairs | 15 years or older | the person (questions addressed to the person; respondent not recorded) | monthly household income in 20 bands; band midpoint (last band 1.25 × lower limit) divided by the modified OECD scale | couples: mean of the two spouses' person weights; adults: person weight |
| Türkiye Older Persons Profile Survey (TYPA) | 2023 | couples with both spouses aged 50+; adults aged 50+ | 50 years or older | the person or a proxy (CEVAP_VEREN) | monthly household income divided by the modified OECD scale | couples: household weight; adults: person weight |
| Türkiye Child Survey (TÇA) | 2022 | sister–brother pairs aged 2–17 years | 0–17 years | the caregiver | monthly household income divided by the modified OECD scale | household weight divided by the number of pairs in the household |

All height and weight values are self-reported (caregiver-reported in TÇA 2022). Sampling strata and primary sampling units are not released; the GYKA 2025 primary sampling units are blocks of about one hundred addresses and this clustering cannot be taken into account. The surveys are analysed separately and are never pooled.

## 3. Eligible group and analytic samples

Couples: a woman and a man living in the same household whose spouse link is reciprocal (each lists the other as spouse), both aged 18 years or older, both with an individual interview, and both with plausible height and weight; equivalized household income must be available. Formal marriage is not required; in GYKA 2025 the share of couples with a civil marriage (FB110) is reported descriptively. All couples of a household are retained and standard errors are clustered on the household. Same-sex spouse records are counted and excluded.

- GYKA 2025: 19,647 couples in 19,204 households. Age is age at the end of the income reference year (31 December 2024). Couples with both spouses aged 50 years or older: 7539 couples.
- TSA 2022: 7037 couples in 6911 households.
- TYPA 2023: 9663 couples in 9639 households; the person file covers ages 50 and over, so all TYPA couples are couples with both spouses aged 50+ and are labelled so in every output.
- Adults (A4, M6): all individually interviewed adults aged 18 years or older with plausible height and weight (GYKA 2025: 57,794), grouped as spouse in household; never married; widowed or divorced; married with spouse not in household (kept as a separate group).
- Sister–brother pairs (K0, K1): never-married sisters and brothers aged 18–34 years linked through the same mother (or the same father when the mother is not a household member) in GYKA 2025 (1449 pairs) and TSA 2022 (466 pairs); sisters and brothers aged 2–17 years with the same biological mother in TÇA 2022 (3939 pairs).

## 4. Research questions

- RQ1 (primary). How does the within-couple difference in body mass index (BMI; wife minus husband) change across the household income rank, and which spouse carries the slope? Estimated in GYKA 2025 and repeated with the same definition in TSA 2022 and TYPA 2023.
- RQ2 (joint distribution). When only one spouse has obesity, at which income levels is that spouse the wife and at which the husband; where in the income distribution does the within-couple difference change sign; and does the similarity between spouses change with income? (three surveys)
- RQ3 (meal-affordability item). Which couples does the meal-affordability item separate on its own, does it carry information beyond the income rank, and where do spouses stand in households that are not income-poor but cannot afford the meal? (GYKA 2025)
- RQ4 (food consumption frequency). Do wives and husbands report eating meat, chicken, or fish; fruit; and vegetables with the same frequency, and does the difference change with income or with meal-affordability deprivation? (GYKA 2025; fruit, vegetables, portions, and sugar-sweetened drinks in TSA 2022)
- RQ5 (own and spouse's characteristics). Does each spouse's BMI vary with his or her own schooling and labor income, or with the spouse's schooling and labor income and the remaining household income? (GYKA 2025; schooling also in TSA 2022 and TYPA 2023)

## 5. Primary model and response coefficient

GYKA 2025, unit couple c:

$$D_c = \alpha + \beta R_c + f_w(\text{age}^{w}_c) + f_h(\text{age}^{h}_c) + \varepsilon_c$$

- $D_c$: within-couple BMI difference, wife minus husband (kg/m²).
- $R_c$: weighted fractional rank of equivalized household income among the couples of the analytic sample (0 poorest, 1 richest; tied incomes receive the mean rank; income rounded to six decimal places before ranking).
- $f_w$, $f_h$: natural cubic splines of the wife's and the husband's age with four degrees of freedom (Section 9.1).
- Weight: household weight HB040. Standard errors clustered on the household.

The response coefficient is $\beta$: the change in the within-couple BMI difference between the poorest and the richest household. In every output this model is named "Primary model". The same table shows three numbers side by side: the wife's BMI slope, the husband's BMI slope and their difference ($\beta$). With identical covariates and the same couples, $\beta$ equals the difference between the two spouse-specific slopes; this equality is verified numerically and the deviation is reported. A stacked version (two rows per couple, couple fixed effects, wife indicator × $R$ and wife indicator × both spouses' age splines) must return the same $\beta$.

Summary contrasts reported with the primary model: fitted values at $R$ = 0.1 and $R$ = 0.9, and the difference in mean $D$ between the top and bottom income quintiles. Two further models stand beside the primary model and do not replace it: Model 2 adds NUTS-1 region fixed effects ("within region"); Model 3 additionally adds both spouses' schooling ("with both spouses' schooling").

Because a constant sex difference in reporting shifts the level of $D$ but not $\beta$, the outcome is the continuous difference. Level-dependent outputs (the income rank at which the difference changes sign, and the share of discordant couples in which the spouse with obesity is the wife) are always reported together with the reporting-shift scenarios of M3.

## 6. Analytic roles

Each analysis answers one question and carries its code in all tables and in the file of reported numbers.

| Code | Analysis | Role | Question (and the study whose measure or explanation it compares) |
|---|---|---|---|
| A0 | Primary model (GYKA 2025) | Primary | RQ1 |
| A1 | Same model in TSA 2022 and TYPA 2023, and in GYKA 2025 couples with both spouses aged 50+ | Replication | Is the slope present in another survey and another year? |
| A2 | Separate income slope for each spouse's BMI, obesity and overweight | Decomposition | Which spouse carries the slope? (only the wife in Chen 2014) |
| A3 | Levels by income quintile and decile; spline of $R$ | Shape | Where is the slope flat and where steep? (inverted U in Aktuna 2026) |
| A4 | Sex-specific slope among all adults, by living with or without a spouse | Bridge | Is the sex difference in slopes larger among adults living with a spouse? (Hanson 2007; Han and Hruschka 2022) |
| J1 | Four couple types; share of discordant couples in which the spouse with obesity is the wife | Joint distribution | RQ2: when only one spouse has obesity, who is it? |
| J2 | Probability that the wife's BMI exceeds the husband's; income rank at which the difference changes sign | Joint distribution | RQ2: where does the difference change sign? |
| J3 | Spousal similarity (correlation, odds ratio) across income | Joint distribution | RQ2: does similarity change with income? |
| B0 | Meal-affordability deprivation contrast (GYKA 2025) | Marker | RQ3: what does the item separate on its own? |
| B1 | Deprivation within income thirds, and deprivation and $R$ in the same model | Added-information check | RQ3: does the item carry information beyond income? |
| B2 | Income poverty × meal-affordability deprivation, four groups | Marker | RQ3: spouses in households not income-poor but deprived |
| C0 | Within-couple difference and agreement in food consumption frequency (GYKA 2025: meat, chicken, or fish; fruit; vegetables) | Secondary outcome | RQ4 |
| C1 | Fruit, vegetables, portions, and sugar-sweetened drinks in TSA 2022 | Replication | RQ4 in another survey |
| E0a | Each spouse's BMI: own schooling and spouse's schooling | Own and spouse | RQ5 (Oreffice and Quintana-Domeque 2010) |
| E0b | Each spouse's BMI: own labor income, spouse's labor income, remaining household income (GYKA 2025) | Own and spouse | RQ5 (García Villar and Quintana-Domeque 2009; Hruschka and Han 2017) |
| E0c | Sequential adjustment of the slope and of the deprivation contrast | How much the coefficient changes | Which characteristics move together with the slope? |
| E0d | Households with and without members younger than 18 years | Subgroup | Is the difference concentrated in households with children? (Martin and Lippert 2012) |
| E0e | Wife's schooling × income quintile cells | Shape | Is the slope present within schooling levels? |
| M1–M8 | Measurement checks | Named measurement question | Section 7 |
| S1–S11 | Sensitivity analyses | Named assumption | Section 8 |
| K0, K1 | Never-married sister–brother pairs (GYKA 2025 and TSA 2022 aged 18–34; TÇA 2022 aged 2–17) | Exploratory comparison, supplement only | Is the same slope present before marriage? |

Specifications by role:

- A1: the primary formula in TSA 2022 and TYPA 2023 and in GYKA 2025 couples with both spouses aged 50+; surveys reported side by side.
- A2: each spouse's BMI on $R$ with the primary covariates; obesity and overweight with linear probability models (percentage points).
- A3: weighted levels by quintile and decile (wife's and husband's mean BMI and obesity share, within-couple difference, with intervals); $R$ replaced by a four-degree-of-freedom natural spline of $R$ for the curves of the difference and of each spouse's BMI (pointwise bootstrap bands). Quintile and decile boundaries and the number of couples per group are shown.
- A4: $\text{BMI} \sim \text{woman} \times R + \text{woman} \times \text{ns}(\text{age}, 4)$, household-clustered, in four groups (all adults, spouse in household, never married, widowed or divorced); the same for the deprivation contrast in GYKA 2025; the income slope in TSA 2022 and TYPA 2023.
- J1: shares of the four couple types by quintile and decile (and by deprivation in GYKA 2025); share of discordant couples in which the spouse with obesity is the wife; linear probability model of this indicator on $R$ and both age splines among discordant couples (percentage points); conditional logistic model (couple strata, wife indicator × $R$) as a sensitivity; the same with overweight (BMI ≥ 25 kg/m²).
- J2: probability that the wife's BMI exceeds the husband's by quintile and its slope on $R$; the crossover (Section 9.4) with bootstrap interval and share of replicates without a crossover, in the three surveys and in GYKA 2025 couples with both spouses aged 50+; in TSA 2022 the income band in which the sign changes is also given.
- J3: spousal BMI correlation and obesity odds ratio by quintile; interaction model of the husband's standardized BMI on the wife's standardized BMI × $R$ (ages in the model), and its logistic counterpart for obesity. If similarity does not change with income, J1 is stated to be a restatement of the two separate slopes.
- B0: $D_c = \alpha + \delta\,\text{Deprivation}_c + f_w + f_h + \varepsilon_c$; the same for the obesity difference, couple types, the share in which the spouse with obesity is the wife, and each spouse's BMI and obesity. Four descriptive shares open every output (wives and husbands with obesity in deprived and non-deprived households). The distribution of deprived couples over income deciles is tabulated.
- B1: deprived versus non-deprived couples within income thirds (three contrasts) and deprivation with $R$ in the same model; a second version of the joint model adds NUTS-1 region indicators and both spouses' schooling in four levels (the adjustment set of Model 3 of A0). The coefficient of the marker in both versions answers only the added-information question.
- B2: income poverty (below 60% of the median equivalized income) × deprivation, four groups; number of couples, each spouse's BMI and obesity, within-couple difference and the share in which the spouse with obesity is the wife.
- C0: for three indicators, within-couple difference in all couples and in models of the A0 and B0 form; wife's and husband's levels by income decile; agreement statistics (Section 10.4).
- C1: daily fruit, daily vegetables, portion difference among those eating them daily, sugar-sweetened drink frequency; same models.
- E0a: each spouse's BMI on own schooling (four levels) and spouse's schooling (four levels) with own age spline; second step adds $R$; higher education versus primary or less, and linear trend per level.
- E0b: each spouse's BMI on own labor-income rank, spouse's labor-income rank and remaining-household-income rank with own age spline; second step adds both spouses' schooling; presence of labor income on a separate row.
- E0c: steps: base; + NUTS-1; + both spouses' schooling; + number of members younger than 18 and household size; + both spouses' employment and physical effort at work; + both spouses' daily tobacco use; + both spouses' leisure-time activity. Coefficient and interval at each step. Labelled "sequential adjustment"; supplement only.
- E0d: $\beta$ and $\delta$ in households with and without members younger than 18 years and as an interaction; the same restricted to couples with the wife aged 25–49 years.
- E0e: within-couple difference in wife's schooling (4) × income quintile (5) cells, unweighted n ≥ 20.

## 7. Measurement checks (M1–M8)

| Code | What changes | Question |
|---|---|---|
| M1 | TYPA 2023: A0, J1 and J2 only in couples in which both spouses answered for themselves | Does proxy reporting carry the slope? |
| M2 | Weight (kg) and height (cm) of each spouse as separate outcomes on $R$ and on deprivation; log weight and log height; slope differences between spouses; repeated in couples with both spouses younger than 65; decomposition of the BMI contrast into weight and height components | Is the BMI slope a weight slope, a height slope or both? |
| M3 | (i) Constant reporting shift: 0.40, 0.75, 1.0, 1.5 and 2.0 kg/m² added to wives' BMI, J1 and J2 recomputed. (ii) Income-dependent reporting difference: k × (1 − R) kg added to the wife's weight (k = 1, 2, 3, 4, 6, 8) and c × (1 − R) cm subtracted from her height (c = 0.5, 1, 2, 3); values of k and c that bring $\beta$, $\delta$ (B0) and the B1 coefficient to zero | How large a reporting difference would remove or move the result? |
| M4 | Share of weight and height values ending in 0 or 5 by sex and income quintile; A0 without couples in which either spouse's weight ends in 0 or 5 | Does digit heaping carry the slope? |
| M5 | GYKA 2025, indirect checks: A0 only in couples whose husband is not working; A0 without couples giving identical answers to all three food items | Does a single household respondent answering for both spouses carry the slope? |
| M6 | GYKA 2025, adults aged 15+: self-reported obesity by NUTS-1 region and sex next to measured obesity from the Turkey Nutrition and Health Survey 2017; Pearson and Spearman correlations over 12 regions for men, women and the women-minus-men difference | Does the regional pattern of self-reported obesity follow measured obesity? |
| M7 | TSA 2022: A0 only in self-respondents | Not estimable: no respondent or interview-mode variable exists in TSA 2022 |
| M8 | Missing and implausible height and weight by sex and income quintile; excluded versus retained couples compared on income, age and schooling; no imputation | Does exclusion depend on sex or income? |

M5's telephone-interview arm and M7 cannot be built because the surveys contain no interview-mode or respondent variable (GYKA 2025, TSA 2022). M6 is a comparison of regional patterns across different years and samples, not a validation study.

## 8. Sensitivity analyses (S1–S11)

Each sensitivity analysis repeats A0, and where needed B0, J1 and C0.

| Code | What changes | Question |
|---|---|---|
| S1 | Outcome is the obesity difference and the overweight difference (−1, 0, +1; linear model in percentage points) | Is the result the same with a binary definition? |
| S2 | BMI standardized within sex (z) | Does the different distribution of BMI in the two sexes carry the result? |
| S3 | Median regression | Do extreme couples carry the slope? |
| S4 | Unweighted estimation | Do the weights carry the result? |
| S5 | Region-stratified household bootstrap; standard error multiplied by √1.5 and √2; design effect that would overturn the result | How much would missing design information affect the interval? |
| S6 | NUTS-2 fixed effects; nuclear households only (HB050 21, 22) | Is the slope present within region and in nuclear households? |
| S7 | Households with a member aged about 0–17 months excluded (GYKA 2025; no pregnancy variable in TSA 2022) | Do pregnancy and the postpartum period carry the slope? |
| S8 | Couples with both spouses younger than 50 and both aged 50+; wife's age in four groups (18–34, 35–49, 50–64, 65+) and age × $R$ interaction | At which ages is the slope present? |
| S9 | TSA 2022 raw band rank; TYPA 2023 square-root-of-household-size scale; GYKA 2025 rank of non-equivalized household income; GYKA 2025 two halves of the top decile | Do the income measure and the top group change the slope? |
| S10 | Plausibility limit BMI 15–50 kg/m² | Do extreme values carry the slope? |
| S11 | Vegetarian or vegan answer counted as "less than once a week" | Does the choice of denominator change the meat indicator? |

Sister–brother comparisons (supplement only, exploratory): K0, in GYKA 2025 and TSA 2022 sister–brother pairs aged 18–34, $D \sim R$ + age difference + mean age, and in GYKA 2025 also the deprivation contrast, with the minimum detectable difference and whether the pair slope can be distinguished from the couple slope; K1, in TÇA 2022 pairs aged 2–17, BMI-for-age z-score difference $\sim R$ + age difference + mean age. These are labelled "exploratory comparison".

## 9. Estimation

### 9.1. Age adjustment

Natural cubic splines (`splines::ns`) with four degrees of freedom for each spouse's age (each person's age in A4; age difference and mean age in K0 and K1 enter linearly). The three interior knots are the 25th, 50th and 75th unweighted percentiles of that spouse's age in the full analytic sample of the survey, and the boundary knots are the minimum and maximum age in that sample. Knots are computed once per analytic sample and stored; they are not re-estimated in subsets or in bootstrap replicates. Samples defined by a restricted age range (GYKA 2025 couples with both spouses aged 50+, the S8 age groups, M2 couples with both spouses younger than 65) receive their own knots, computed once from that restricted sample. The design matrix is checked for full column rank before every fit; a rank-deficient design stops the analysis. Age coefficients are not interpreted.

### 9.2. Weighted linear models and household-clustered standard errors

All linear models (including linear probability models) are fitted by weighted least squares with the survey weight. Standard errors are household-clustered linearization standard errors (survey design with households as clusters and the survey weight, no strata), equivalent to the cluster-robust sandwich estimator with the factor G/(G − 1), where G is the number of households. Intervals are Wald 95% intervals, estimate ± 1.96 × standard error. The label in every output is "95% CI, household-clustered". These intervals are not called design-based.

### 9.3. Region-stratified household bootstrap

For A0, B0, J1 and J2 a region-stratified household bootstrap is added (strata: GYKA 2025 NUTS-2 regions, HB031; TYPA 2023 NUTS-1, IBBS_1; TSA 2022 pseudo-NUTS-1, IBBS1_SOZDE). In each replicate, within each stratum, as many households as the stratum contains are drawn with replacement; all couples of a drawn household enter together; the replicate weight of a couple is its survey weight multiplied by the number of times its household was drawn. The income rank $R$ is recomputed in every replicate from equivalized income with the replicate weights. Age knots and the knots of the spline of $R$ are held fixed. B = 2000 replicates, fixed seed, percentile interval (2.5th and 97.5th percentiles). The label is "95% bootstrap interval, region-stratified household bootstrap". The same procedure gives the pointwise bands of the A3 curves.

Statistics defined in a subsample of the analytic sample (GYKA 2025 couples with both spouses aged 50+, TYPA 2023 couples in which both spouses answered for themselves, subgroups): the point estimate uses $R$ of the full analytic sample (Section 10.2); in each replicate the households of the full analytic sample are resampled, $R$ is recomputed over all couples of the replicate, and the subsample is selected immediately before the statistic is computed. The households are drawn from a list sorted by stratum and household identifier, so that the replicates do not depend on the row order of the data files. The bootstrap is run only on the analytic sample; the stored $R$ must equal the rank recomputed from the data supplied, otherwise the computation stops.

### 9.4. Income rank at which the difference changes sign

$D$ is regressed, with the survey weight and without age adjustment, on a natural cubic spline of $R$ with four degrees of freedom (interior knots at the 25th, 50th and 75th unweighted percentiles of $R$ in the full analytic sample; boundary knots at 0 and 1). The crossover is the smallest value of $R$ in [0, 1] at which the fitted curve changes sign from positive to negative, located on a grid of 1001 points and refined by root finding between the two grid points. If the curve has no such sign change the crossover is undefined, and the reason is recorded: the curve is positive on the whole of [0, 1] (crossover above 1), the curve is nowhere positive on [0, 1] (crossover below 0), or the curve changes sign only from negative to positive. In the bootstrap, replicates whose curve stays positive are counted as crossovers above 1 and replicates whose curve is nowhere positive as crossovers below 0; both enter the percentile calculation, and a percentile that falls in such a censored region is shown as ">1" or "<0". Replicates with only a negative-to-positive sign change cannot be placed on this scale; they are left out of the percentiles and their share is reported. If the full-sample curve has no crossover, no interval is reported. Each row reports the shares of replicates without a crossover by reason and the share of replicates with more than one sign change. The same computation is repeated with a constant added to wives' BMI (M3 scenarios).

### 9.5. Uncertainty-related quantities

- Minimum detectable difference: 2.8 × standard error (80% power, two-sided 5% level), for every primary and secondary coefficient.
- Design effect that would overturn the result: (|estimate| / (1.96 × standard error))², the factor by which the variance would have to grow for the interval to touch zero. It is reported only for estimates whose interval excludes zero.
- For every coefficient whose interval includes zero, the magnitude excluded by the interval, max(|lower limit|, |upper limit|), is reported in the unit of the outcome (kg/m², percentage points or score points).
- Confidence intervals and bootstrap intervals are never mixed in one column; the column heading states which one is shown.

## 10. Variable definitions (summary)

### 10.1. Body mass index

BMI = weight (kg) / height (m)². Plausibility rule (all surveys): height 120–220 cm, BMI 12–60 kg/m², weight (kg) < height (cm). Obesity BMI ≥ 30 kg/m², overweight BMI ≥ 25 kg/m², underweight BMI < 18.5 kg/m² (descriptive only). Couple types: neither with obesity, only the wife, only the husband, both. Discordant couples: only one spouse with obesity. In TÇA 2022 BMI is converted to the WHO 2006 (24–59 months) or WHO 2007 (60–215 months) BMI-for-age z-score; |z| > 5 is excluded.

### 10.2. Household resources

- Income rank $R$ (Section 5), within the couples of the analytic sample of each survey; within all adults for A4; within the sister–brother pairs for K0 and K1. Quintiles and deciles are cut from $R$ for description only. In subsamples (GYKA 2025 couples with both spouses aged 50+, M1, the A4 groups and other subgroups) $R$ keeps its value from the full analytic sample and is not re-ranked within the subsample; the knots of the spline of $R$ are those of the full analytic sample (Section 9.4).
- Meal-affordability deprivation (GYKA 2025): inability to afford a meal with meat, chicken, or fish, or a vegetarian equivalent, every second day (HE090 = 2; EU-SILC counterpart HS050). It is treated as a household marker, not as a food insecurity scale.
- Income poverty (GYKA 2025): equivalized income below 60% of the weighted median.

### 10.3. Spouses' characteristics

- Schooling in four levels: primary or less; lower secondary or basic; upper secondary; higher education.
- Labor income (GYKA 2025): wages, salaries, daily wages and self-employment income, cash and in kind; remaining household income = household income minus both spouses' labor income; the three amounts converted to weighted ranks within couples.
- Employment; physical effort at work in three levels (not working; mostly sitting or standing; physically active); no leisure-time physical activity; daily tobacco use.
- Household: number of members younger than 18 years, presence of a member aged about 0–17 months (GYKA 2025), household size, household type (GYKA 2025), region.

### 10.4. Food consumption frequency

- GYKA 2025 meat, chicken, or fish (last 12 months): indicator "less than once a week"; couples with a vegetarian or vegan answer are removed from the denominator (S11 counts them as less than once a week).
- GYKA 2025 fruit and vegetables or salad; TSA 2022 fruit and vegetables or salad: indicator "every day".
- TSA 2022 portions among those eating fruit or vegetables daily; sugar-sweetened soft drinks; 100% fruit or vegetable juice.
- For each item: difference in the indicator (wife minus husband, percentage points), share of couples in the same category, weighted kappa (linear disagreement weights on the ordered categories, survey-weighted cross-table) with both spouses' marginal distributions, and the shares of couples in which the wife or the husband reports the lower frequency. Percentage agreement is never reported alone. The kappa weights use the full ordered scale of the item (GYKA 2025 meat, chicken, or fish 0–3; GYKA 2025 fruit and vegetables 0–5; TSA 2022 items 0–4), also in subgroups in which a category is not observed; the original survey codes, which are not ordered, are never used.
- These items measure frequency only; quantity, energy and diet quality were not measured.

## 11. Justification classes for thresholds and rules

- A: external standard (WHO adult BMI classes and growth references, EU at-risk-of-poverty threshold, EHIS daily-consumption indicator, modified OECD equivalence scale, WHO z-score flag).
- B: rule used in a published study with the same data (TSA 2022 band midpoint and last-band rule).
- C: limit without an external criterion, declared before the analysis (plausibility rule, quintiles and deciles, the meat denominator rule).

## 12. Replication criterion

If the slope in TSA 2022 and in TYPA 2023 has the same sign as the primary slope and its confidence interval (95% CI, household-clustered) excludes zero, the result is described as "replicated in the same direction". The criterion is applied to each survey separately. Magnitudes are reported side by side; no test of equality is performed and the surveys are not pooled.

## 13. Multiple comparisons

There is one primary coefficient: $\beta$ of A0. All other estimates are reported with their intervals; no search for significant results is made, p-values are not used for selection, and no multiplicity correction is applied.

## 14. Reporting rules

- Slopes are written as associations ("was associated with"); contrasts as "differed by". The meal-affordability item is a marker. No causal wording.
- Level-dependent outputs (crossover, share in which the spouse with obesity is the wife) appear only together with the M3 shift scenarios.
- The women's obesity pattern across income deciles is described with its shape (A3); a linear slope is a summary of that shape.
- Cells with an unweighted n below 20 are merged or shown as "<20".
- Within-couple mean differences are not presented as results unobtainable from separate samples; that property belongs to J1–J3 and E0a–E0b.
- Table 2 shows estimates with household-clustered 95% confidence intervals; for each of its rows, the minimum detectable difference, the design effect that would overturn the result, and the bootstrap interval are reported in the Supplementary Materials (Amendment 7).

## Amendments

Entries are dated and added in order; none is deleted.

Version 1.0 (23 December 2026, 05:24:37 local time; MD5 bb6052ebb0dcceaa0ffeae55ae59c79d) is kept unchanged in the project log. Version 1.1 (23 December 2026, 05:57:37 local time; MD5 bc5d84d48684b443f3e1096dd2e53c0b) is kept unchanged in the project log; version 1.2 adds Amendment 6. Version 1.2 (23 December 2026, 21:48:15 local time; MD5 b9c2adcd66a9b1e21a8100a220f469d1) is kept unchanged in the project log; version 1.3 adds Amendment 7. Version 1.3 (24 December 2026, 01:15:44 local time; MD5 7614071cfc805c6550a3ba0658d50dd7) is kept unchanged in the project log; version 1.4 adds Amendment 8. Version 1.4 (24 December 2026, 03:26:36 local time; MD5 6cbef5312d97dd55ba20de3db4d0c482) is kept unchanged in the project log; version 1.5 adds Amendment 9.

| No | Date | Section | Change | Reason |
|---|---|---|---|---|
| 1 | 23 December 2026 | Opening paragraph | Replaced "This plan was written and dated before any regression model was fitted to the analytic data. Up to this date only counts, proportions and weighted means were computed (sample flows, data checks and the verification of the counts listed in the analysis instructions)." with the present wording, which states that no model had been fitted with the definitions of this plan and that the exploratory analysis of Section 1 had fitted models to the same surveys. | The original sentence could be read as saying that no model had been fitted to these data, which contradicts Section 1. Wording only; no definition changed. |
| 2 | 23 December 2026 | 9.3; 10.2 | Added the paragraph on statistics defined in subsamples (point estimate with $R$ of the full analytic sample; replicates resample the full analytic sample, recompute $R$ over all couples of the replicate and select the subsample immediately before the statistic), the sorted household list, and the requirement that the bootstrap runs on the analytic sample. Added to 10.2 that $R$ is not re-ranked in subsamples and that the spline of $R$ keeps the knots of the full analytic sample. | Version 1.0 defined $R$ within the analytic sample of each survey but did not say how subsamples are handled in the bootstrap; applied to a subsample, the code used the full-sample $R$ for the point estimate and a subsample re-ranking in the replicates. The definition of $R$ in 10.2 of version 1.0 is unchanged; this amendment makes the estimation follow it. The sorted list makes the replicates independent of the file row order. |
| 3 | 23 December 2026 | 9.4 | Replaced "The interval is the percentile interval of the bootstrap replicates in which a crossover exists, and the share of replicates without a crossover is reported." with the present rule: the reason for a missing crossover is recorded; replicates whose curve stays positive (crossover above 1) or is nowhere positive (crossover below 0) enter the percentiles as censored values, shown as ">1" or "<0"; replicates with only a negative-to-positive sign change are left out and counted; no interval is reported when the full-sample curve has no crossover; shares by reason and the share with more than one sign change are reported. | Dropping the replicates without a crossover truncates the interval on the side where the crossover moves towards 1 and makes it too narrow; this matters for the M3 shift scenarios. The point estimate and the definition of the crossover are unchanged. |
| 4 | 23 December 2026 | 9.5 | Replaced "the magnitude excluded by the interval is reported in the unit of the outcome" with the explicit quantity max(\|lower limit\|, \|upper limit\|) in the unit of the outcome; added that the design effect that would overturn the result is reported only for estimates whose interval excludes zero. | For an interval that includes zero the formula gives a value below 1, which does not have the meaning of an overturning design effect. |
| 5 | 23 December 2026 | 10.4 | Added that the kappa weights use the full ordered scale of each item (GYKA 2025 meat 0–3, fruit and vegetables 0–5; TSA 2022 0–4), also in subgroups in which a category is not observed, and that the unordered survey codes are never used. | Building the categories from the observed values shortens the distances when a middle category is empty in a subgroup, so kappa would not be comparable across subgroups. |
| 6 | 23 December 2026 | 6 (B1) | Replaced "B1: deprived versus non-deprived couples within income thirds (three contrasts) and deprivation with $R$ in the same model. This coefficient answers only the added-information question." with the present wording, which adds a second version of the joint model with NUTS-1 region indicators and both spouses' schooling in four levels (the adjustment set of Model 3 of A0); the marker coefficient in both versions answers only the added-information question. | The exploratory analysis that preceded this plan adjusted the marker for region and schooling; the second version makes the comparison with it possible. The second version was specified and fitted on 23 December 2026 after the results of the analyses, including the first version of the joint model, had been seen; it is entered here on the same date. The first version is unchanged and remains the specification of B1. |
| 6 (spelling) | 23 December 2026 | 4; 6; 10.3 | "labour" changed to "labor" (RQ5, E0b row and specification, labor income definition). | Spelling aligned with the American English used in all outputs; wording only, no definition changed. |
| 7 (a) | 24 December 2026, after the main results | 8 (sister–brother comparisons) | Two exploratory rows added to K0. First, the BMI slopes on $R$ of sisters and of brothers, fitted separately (sister's BMI and brother's BMI, each $\sim R$ + age difference + mean age; GYKA 2025 and TSA 2022). Second, couples in which both spouses are aged 18–34 years: slopes of wives, husbands, and the within-couple difference as in A0, with the age-spline knots of this restricted sample and $R$ of the full analytic sample. | The pair slope and the couple slope have the same size; the separate slopes show which member of the pair carries it, and the couple row covers the age range of the pairs. Exploratory, supplement only. The rows were specified and computed on 24 December 2026 after all main results had been seen. |
| 7 (b) | 24 December 2026, after the main results | 6 (A4) | An exploratory A4 row added for adults aged 18–34 years: the BMI slopes on $R$ of women and of men in the spouse-in-household group and in the never-married group, and the never-married minus spouse-in-household difference between the slopes for each sex, from one model in which every term is interacted with group and sex. $R$ keeps its value among all adults. The age spline uses knots computed once from the adults aged 18–34 years in these two groups and shared by both groups (Section 9, samples defined by a restricted age range). | Compares the slopes of married and never-married adults in the age range of the sister–brother pairs. Exploratory, supplement only. Specified and computed on 24 December 2026 after all main results had been seen. |
| 7 (c) | 24 December 2026, after the main results | 8 (S8); 10.2 | A sensitivity row added to S8: GYKA 2025 couples with both spouses aged 50+, with $R$ re-ranked among these couples (weighted fractional rank within the subsample) and the age-spline knots of this subsample; A0 only. The rule in 10.2 that $R$ is not re-ranked in subsamples is unchanged and remains the specification of A1, J2, and all other subsample analyses. | In TYPA 2023 $R$ is ranked among couples with both spouses aged 50+; the row makes the GYKA 2025 50+ estimate comparable with it. Sensitivity only. Specified and computed on 24 December 2026 after all main results had been seen. |
| 7 (d) | 24 December 2026, after the main results | 8 (S9) | A sensitivity row added to S9: TSA 2022 couples in households with a gap in the person row numbers (largest person number greater than the number of person records of the household) excluded; $R$ and the knots are those of the full analytic sample; A0 only. | In these households the modified OECD scale may be computed from an incomplete member list. Sensitivity only. Specified and computed on 24 December 2026 after all main results had been seen. |
| 7 (e) | 24 December 2026, after the main results | 14 | Added the rule that Table 2 shows estimates with household-clustered 95% confidence intervals and that, for each of its rows, the minimum detectable difference, the design effect that would overturn the result, and the bootstrap interval are reported in the Supplementary Materials. | Readability of the main table. Section 9.5 is unchanged: these quantities are still reported for every coefficient. |
| 7 (spelling) | 24 December 2026 | 2; 4; 6; 10.2; 10.4 | Section 2: "Turkish Health Survey" changed to "Türkiye Health Survey", "Turkish Elderly Profile Survey" to "Türkiye Older Persons Profile Survey", and "Turkish Child Survey" to "Türkiye Child Survey". "meat, chicken or fish" changed to "meat, chicken, or fish" (5 places), with the serial comma in the RQ4 and C1 lists. In all outputs the surveys are named SILC 2025, Health Survey 2022, Older Persons Survey 2023, and Child Survey 2022, with the full names at first mention (Income and Living Conditions Survey 2025, Türkiye Health Survey 2022, Türkiye Older Persons Profile Survey 2023, and Türkiye Child Survey 2022); this plan keeps the Turkish abbreviations as codes. | Published English survey names and the serial comma used in all outputs; wording only, no definition changed. |
| 8 (a) | 24 December 2026, after the main results | 6 (A4) | Exploratory rows added to the A4 rows for adults aged 18–34 years of Amendment 7 (b), in GYKA 2025 and TSA 2022: the same models with own schooling (four levels) added and, in a second step, own schooling and working status added, each term interacted with group and sex, for adults aged 18–34 years and, separately, for adults aged 25–34 years. Reported as in Amendment 7 (b): the slopes of women and of men in each group, their difference, and the never-married minus spouse-in-household difference between the slopes for each sex, with interval and minimum detectable difference. $R$ keeps its value among all adults; the rows for adults aged 25–34 years use knots computed once from the adults aged 25–34 years in the two groups (Section 9.1, samples defined by a restricted age range). | Asks whether the difference between the slopes of married and never-married women arises because the two groups differ in schooling and work. Exploratory. Specified and computed on 24 December 2026 after all main results, including the rows of Amendment 7, had been seen. |
| 8 (b) | 24 December 2026, after the main results | 6 (A4) | The rows of Amendment 7 (b) for adults aged 25–34 years, without schooling, with the knots of this age range. | Asks whether the difference arises because never-married adults are younger and more often students. Exploratory. Specified and computed on 24 December 2026 after all main results had been seen. |
| 8 (c) | 24 December 2026, after the main results | 6 (A4) | The rows of Amendment 7 (b) for adults aged 18–34 years with the spouse-in-household group restricted to adults in households without members younger than 18 years; the never-married group is unchanged; $R$ and the knots are those of the rows of Amendment 7 (b). | Asks whether the difference arises from having children. Exploratory; its interval is expected to be wide. Specified and computed on 24 December 2026 after all main results had been seen. |
| 8 (d) | 24 December 2026, after the main results | 6 (K0 row); 8 (sister–brother comparisons); Amendment 7 (a) and (b) | Panel (d) of Figure 3 shows, for adults aged 18–34 years, the slopes of body mass index on $R$ of sisters and brothers (K0, Amendment 7 (a)), of never-married women and men, and of women and men living with a spouse (A4, Amendment 7 (b)), in GYKA 2025 and TSA 2022. For these slopes the wording "supplement only" (Section 6, K0 row; Section 8, sister–brother comparisons; Amendment 7 (a) and (b)) no longer applies; all other K0 and K1 results remain in the supplement. The label "exploratory" is unchanged. | The slopes are shown in the main text beside the main results. Their role as exploratory comparisons is unchanged; no estimate or definition changes. |
| 9 (a) | 24 December 2026, after the main results | 6 (J1); 14 | For each survey, for all couples and for each income quintile, and under each constant shift scenario of M3, the share of wives among discordant couples expected if the obesity of wives and husbands were independent, $p_w(1 - p_h) / [p_w(1 - p_h) + p_h(1 - p_w)]$, where $p_w$ and $p_h$ are the weighted shares of wives and of husbands with obesity among all couples of the group, the wife's obesity defined from the shifted BMI; reported beside the observed share, with the highest minus lowest quintile difference of the observed and of the expected share. | Shows how much of the change of the J1 share across income follows from the two spouses' separate obesity shares. Descriptive; no model. Given under every shift scenario because the share depends on the level of reported BMI (Section 14). |
| 9 (b) | 24 December 2026, after the main results | 6 (J2); 9.4 | In TSA 2022, the weighted mean within-couple difference with its household-clustered 95% CI in each of the 20 household income bands (a band with fewer than 20 couples combined with the next band), and the weighted shares of all analytic couples and of the couples in quintile 5 that are in the top band. | Equivalized income is the band midpoint divided by the equivalence scale, so within the top band couples are ordered by household composition; the band summary describes the difference across the bands themselves beside the crossover of 9.4. Descriptive. The crossover of 9.4 is unchanged. |
| 9 (c) | 24 December 2026, after the main results | 6 (A3); 9.3 | In GYKA 2025, the household income rank at which the age-standardized spline curves of wives' and husbands' mean BMI (A3) intersect: the first rank at which their difference changes from positive to non-positive, on a grid of 1001 equally spaced ranks with linear interpolation, with the percentile interval from the same bootstrap replicates as the curves (9.3) and with censored values shown as in 9.4; under each constant shift scenario of M3 the wives' curve is moved up by the constant. | The curves of Figure 2(a) intersect at a rank that differs from the crossover of 9.4, which is located on a fit without age adjustment; this row gives the value of the visible intersection. Descriptive. The crossover of 9.4 is unchanged. |
| 9 (d) | 24 December 2026, after the main results | 6 (A4); Amendment 7 (b) | For the adults aged 18–34 years of Amendment 7 (b), in GYKA 2025 and TSA 2022, by group and sex: the weighted share with the mother or the father in the household (GYKA 2025, FK230 or FK220 recorded; TSA 2022, the mother's or the father's line number recorded), mean age, the share with higher education, and the share currently working; among never-married adults, the weighted share who are members of the sister–brother pairs of K0. Shares based on fewer than 20 unweighted persons are shown as "<20". | Household income rank refers mostly to a household that includes a parent among never-married adults and to the couple's own household among adults living with a spouse; the two groups are described on these characteristics. Exploratory, descriptive; no model. |
| 9 (e) | 24 December 2026, after the main results | 10.1; 3; 14 | Table 1 shows underweight (10.1) for wives and husbands in every column, and its note gives the weighted share of GYKA 2025 analytic couples in which both spouses reported a civil marriage (FB110; Section 3), with all analytic couples as the denominator. | Places in Table 1 the two descriptive quantities defined in 10.1 and Section 3. Descriptive; no definition changes. |
| 9 (f) | 24 December 2026, after the main results | 7 (M5) | For the GYKA 2025 couples whose husband is not working (M5), the weighted mean age of wives and of husbands and the weighted share of couples in which both spouses are aged 50 years or older. | The slope differs by age group (S8) and the model adjusts for the main effect of age only; the age composition of this subsample is reported beside the M5 estimate. Descriptive; the M5 estimate is unchanged. |
