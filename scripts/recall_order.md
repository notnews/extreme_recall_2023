# Recall order and extremity

Tables 1 and 3 describe the first position as 1 and the third as 0. The three positions therefore take values 1, 0.5 and 0. The fitted slope gives the estimated difference between the first and third positions under the linear model. The observed means need not fall on that line.

| Open-ended mentions | Study 1 | Study 2 |
|---|---:|---:|
| Scored mentions | 1,879 | 2,952 |
| Mean extremity, first | 0.628 | 0.850 |
| Mean extremity, second | 0.459 | 0.798 |
| Mean extremity, third | 0.453 | 0.781 |
| Fitted first minus third | 0.178 | 0.072 |
| Standard error, clustered by respondent | 0.013 | 0.004 |
| Fitted difference, Democratic prompt | 0.284 | 0.010 |
| Fitted difference, Republican prompt | 0.065 | 0.134 |

The model gives each scored mention equal weight. People who give more answers contribute more mentions. The pattern can reflect both order and differences in who gives a second or third answer.

## Coding

The earlier position values were 1, ⅔ and ⅓. On that scale the fitted first-to-third difference is two-thirds of the coefficient. Changing the position scale alone preserves fitted values. The following scoring choices also affect the sample or outcomes.

- Apply the party and inclusion rules before assigning scores, including for ambiguous answers. In Study 1, the name coding includes [Chuck Hagel](https://www.senate.gov/states/NE/senators.shtml) and [Orrin Hatch](https://www.senate.gov/states/UT/senators.shtml) under Democratic prompts. Both were Republican senators. The scoring rule omits those two mentions.
- For Bush and Clinton, weight the two candidate scores by their unambiguous mentions within the same study. In Study 2, for example, 25 of 32 unambiguous Bush mentions are George W. Bush. Each ambiguous Bush mention therefore gets the score (25 × 1.348 + 7 × 1.282) / 32. For this linear model, averaging the scores gives the same slope as averaging fits over allocations with these probabilities and fixed scale endpoints. The standard errors condition on these weights.
- Orient scores toward the party in the question and rescale to 0–1 within study. Assigning all ambiguous mentions to the more moderate or to the more extreme family member gives fitted first-to-third differences of 0.167 and 0.179 in Study 1 and 0.073 and 0.072 in Study 2.

## Limits of the archive

The [manuscript](../ms/recall.pdf) reports 2,960 mentions in Table 3. The supplied files yield 2,952 eligible mentions with scores. The two studies use different scale endpoints. The magnitudes depend on which politicians set those endpoints. In Study 2, omitting the two uncertain links to the New York judicial candidate and the New Jersey legislative candidate gives 0.072 with the original endpoints and 0.095 after rescaling the retained scores.

For the separate closed-ended model in Table 4, the adjusted specification includes politician gender as shown in the manuscript. At 18,325 observations, the fitted extremity coefficients are 0.375 and 0.161, compared with 0.17 and 0.09 in the manuscript. Adding gender alone moves the adjusted coefficient from 0.158 to 0.161. The archive does not establish the reason for the remaining discrepancy.

Run `Rscript --vanilla tests/recall_order.R` to check the order transformation, allocation rules, and scale endpoints. The model estimates come from [Study 1](01_results_w1.R) and [Study 2](02_results_w2.R).
