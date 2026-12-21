# Relevant variables: decisions taken without the PI

The PI's "Relevant Variables" list asks for several derived variables and leaves some questions open. The PI was unavailable, so this document records:
- the assumption made for each open question and the evidence behind it, and
- the questions that genuinely need the PI (section C).

Each assumption is implemented in code and can be changed in one place, named in the right-hand column. Counts are from the 2026-12-21 pipeline run.

Status: implemented on branch `pi-variables-derived` (stacked on `pi-relevant-variables`, PR #8).

---

## A. Derived variables

### A1. Final `Gender` (1 Female, 2 Male, 3 Other, 4 Dubious answer, 666 Prefer not to answer, 999 missing)

The PI's definition: female = women + trans women; male = men + trans men; other = queer/non-binary and "other" (including a blank option with text in `Gender_other`); prefer not to answer; dubious; missing.

**Second stage / AUTO.** Built directly from `Gender_v2`: Female → 1, Male → 2, Other → 3, Prefer not to answer → 666. A missing answer with text in `Gender_other` → 3.

**First stage.** Built from `Gender_v1` as the participant's identity:
- Female / Transgender woman → 1
- Male / Transgender man → 2
- Queer/Non-binary / Other → 3
- Prefer not to answer → 666
- missing, but text in `Gender_other` → 3

This is then adjusted for dubious answers:
- **BR_PILOT, BRPT_277273, US_216254, US_868141.** The PI team's own `Gender_final` (external files) is used:
  - Their 1 (woman) or 2 (man) is kept. This includes cases where they resolved a Sex/Gender mismatch.
  - Their 3 (TGNC) is mapped through the identity above, so a trans woman → 1, a trans man → 2 and queer → 3.
  - A participant with **no** `Gender_final` whose Sex and gender answers contradict each other (Sex woman + gender man, or vice versa) → 4 "Dubious answer". In the PI team's files, dubious cases are stored as blank, not 999.
- **IT_277273, SI_277273.** There's no PI-team file, so the same contradiction rule is applied directly (3 participants).
- **CN_277273.** The contradiction rule is **not** applied; see A1a.

Code: `derive_gender()` in `src/utils/derive_functions.R`. The PI team's `Gender_final` is also kept as its own column (BR/PT/US only).

#### A1a. CN: Sex and Gender codes contradict for 93% of participants (needs PI)

In survey 277273's Chinese-language versions, Sex and Gender agree for only 6% of participants, against 93–100% in every other language. So the Chinese translation of one of the two questions has woman/man swapped. The stored labels are the Portuguese template's, so they can't show which one.

The available evidence favours **Gender coded correctly and Sex swapped**, but it's weak:
- In the few life-goal texts that mention a gendered partner or parental role, 4 of 5 fit that direction.
- The CN gender answers give a female majority, which is typical of these samples.

Decision:
- `Sex` is left **unchanged**.
- CN's final `Gender` uses the gender question.
- No CN participant is flagged as dubious.

The PI or the CN team must confirm which question is swapped. If it's Gender, CN's `Gender` and `Gender_v1` must be swapped instead.

### A2. `LGBT` (1 Not LGBT, 2 LGBT, 666 Prefer not to answer)

First stage only, since only the first stage asked sexual orientation.
- **2** if orientation is homosexual, bisexual or "other", or gender identity is trans woman, trans man or queer/non-binary.
- **1** if orientation is heterosexual (and no trans/queer identity).
- **666** if orientation was "prefer not to answer".

For BR_PILOT, BRPT and US, the PI team's own `LGBT` value is used wherever they provided one. The rule reproduces their coding for 3,408 of 3,450 participants. The orientation "other" → LGBT step matches their blanked-orientation cases (BRPT: 37 "other" vs their 38).

The pilot (BR_PILOT) didn't ask sexual orientation, so only the 3 pilot participants the PI team coded have a value. The rest are 999.

Code: `derive_lgbt()`.

### A3. `*Time` totals (`ImmigrationTime`, `RelationshipTime`, `HealthProblemTime`, `PsyTreatmentTime`, `PsyTreatmentPastTime`)

Computed as `years + months / 12` (months missing → 0; years missing → missing) for every first-stage dataset. This reproduces the PI team's values in all but 2 of about 3,400 cases.

Code: `compute_time_totals()`.

### A4. `HealthProblem_real`, `PsyDiagnosis_real`

**Not created.** Both columns are empty in the PI team's files (one value in total), and recreating them would mean judging free-text answers by hand. → PI (section C).

### A5. `National` (1 Not a foreigner, 2 Foreigner who grew up in the country, 3 Foreigner who did not grow up in the country)

- **`Citizen` = 1 → 1.**
- **First stage, `Citizen` = 0:** "moved to the country before age 12" (the PI's rule) → 2, otherwise 3.
  - Age at move = `Age − (ImmigrationTime_years + months/12)`.
  - A non-citizen who answered "Yes, I live in the country where I grew up" lives outside the data-collection country → 3.
  - Time abroad unknown → 999.
  - Counts: 20 coded 2, 36 coded 3, 19 unknown or abroad.
- **Second stage, `Citizen` = 0:** `Origin` (where they grew up) matches the data-collection country → 2. Another country → 3. No usable answer → 999.
  - Matching is case-insensitive against English and local-language country names; see `COLLECTION_COUNTRY_PATTERNS` in `config/derivations.R`.
- **`Citizen` = 990 (RS_AUTO, RU_AUTO_2, SK_AUTO, not asked) → 990.**
- **IT_AUTO** has `Citizen` = 1 by an earlier pipeline decision (local participants only), so it gets 1.

**First-stage wording.** The PI's doc says the first stage asked where participants were *born*. The survey's own follow-up item reads "Do you currently live in the country where you grew up?", i.e. it refers to where they *grew up*. Either way, the classification above only uses `Citizen` and the age at the move.

Caveat: 16 ES_999625 non-citizens grew up in Mexico (see the reverted ES→MX changes in PR #7). They're coded 3 as the data stands.

Code: `derive_national()`.

### A6. `Education_general` (1 Incomplete elementary, 2 Elementary, 3 High school, 4 Higher education)

The PI suggested these four categories. Each source is mapped by **highest level completed**:

| Source | 1 | 2 | 3 | 4 |
|---|---|---|---|---|
| `Education` (1–10) | 1 Some primary | 2 Complete primary, 3 Some secondary | 4 Complete secondary, 5 Some bachelor's | 6–10 Complete bachelor's or above (including "some" master's/doctoral) |
| `Education_NL` (1–8) | 1 Primary not completed | 2 Primary, 3 Lower secondary/vocational (VMBO/MBO-1) | 4 Upper secondary (HAVO/VWO/MBO-2–4) | 5–8 HBO, WO, master's, doctorate |
| `Education_SK` (1–5) | — | 1 Primary | 2–3 Secondary with or without school-leaving exam | 4–5 Bachelor's, master's or higher |
| `Education_RS` (free text) | "no / incomplete primary" | "primary school", "4th year of high school" (still in school) | "secondary school", "currently studying" / "first year of university", vocational ("V stepen", "Ausbildung") | faculty/academy, "Viša škola", master's, doctorate (incl. currently a doctoral or master's student) |

Serbian answers that aren't an education level (a job title, "literate", a refusal, jokes; 5 participants) → 999. Mapping table: `EDUCATION_RS_GENERAL` in `config/derivations.R`.

The name is `Education_general`, not `education`, because SPSS variable names are case-insensitive and it would clash with `Education`.

Code: `derive_education_general()`.

### A7. Single `Industry` and `Position` variables (CN)

- **One box ticked:** the box number (1–14 for Industry, 1–5 for Position).
- **More than one ticked:** 98 "More than one option selected" (3 Industry and 1 Position participant).
- **None ticked:** 999.
- **Other datasets:** 990.

The category **names** are missing from every export, so the labels are placeholders ("Option 1", …) until the PI supplies them. The raw `Industry_SQ*` / `Position_SQ*` flags are kept.

Code: `collapse_checkboxes()`.

### Outcome (2026-12-21 run)

- **`Gender`, dubious (4):** 11 in BRPT and 3 in IT/SI.
  - The PI team's `Gender_final` overrides the identity rule in 4 BRPT cases where they resolved a "woman" answer to man.
  - All 9 trans men → male, the 1 trans woman → female, all 14 queer/non-binary → other.
- **`National`:**
  - First stage: BRPT 18 coded 2 and 28 coded 3; CN 14 coded 3.
  - Second stage: RU 37 coded 2 (non-citizens who grew up in Russia); ES 17 coded 3 (the Mexico-raised group).
- **`Education_general`:** 999 for under 1% of participants.
- **`Industry` / `Position`:** 182 CN participants each; 3 and 1 multi-ticks.
- **Unchanged participants.** Rows and `clean_summary` are identical to PR #8. The only changes to existing columns are:
  - the `*Time` totals filled for the other first-stage datasets (BR_PILOT's existing values are reproduced exactly);
  - the one pilot `FinancialDependency` row 0 → 999;
  - empty scale blocks 999 → 990: the `Ep` grid outside MX/TR, and US_868141's PANAS/SWLS/EASY. Those three were in that dataset's export, but only 2 of 1,466 raw participants answered them and neither survived cleaning, so they weren't administered there in practice.

---

## B. Other decisions

| Question | Decision | Where |
|---|---|---|
| SK's own sociodemographics | **Included**, like Caste/Marital/finance for other countries. They're renamed with an `_SK` suffix (`children` would otherwise clash with `Children` in SPSS): `Marital_SK`, `HouseholdSize_SK`, `Children_SK`, `Residence_SK`, `ResidenceSize_SK`, `Region_SK`, `Handedness_SK`, `Religiosity_SK`, `SurveyDifficulty_SK`, with English labels. SK's attention checks were passed by every participant, so there's nothing to filter | `01_split.R` (Slovakia), `config/variables.R` |
| Pilot-only `Occupation_yes`, `Religion_yes`, `Relationship_yes`, `FamilyIncome_pc` | **Excluded.** These are pilot-only summaries the PI team derived, and they're not on the PI's list | — |
| "Not asked" vs "not answered" for scales | A scale whose items are **completely empty** in a dataset is treated as not collected (990) rather than 999. This affects the `Ep_X*_Y*` grid outside MX/TR | `drop_empty_scale_blocks()` |
| TR race items (5 of 917 answered) | Left as 999. Some participants did see the question, so "not collected" isn't certain | — |
| Ages (under 18, the age of 2 in SK, 91–99) | **Kept unchanged.** No participant is dropped or recoded for age; the dictionary flags these values | — |
| `FinancialDependency` = 0 (one BR_PILOT row, an unlabelled code) | → missing (999) | `01_split.R` (Brazil pilot) |
| `ChildrenAge_under` = 666 (2 pilot rows) | Labelled "Prefer not to answer", consistent with every other 666 | `config/variables.R` |
| `FamilyIncome` in local currencies | Kept raw. Converting needs currency/year information | — |
| Quality checks for second-stage additional measures (e.g. ID's IPIP, PANAS, ZTPI) | **No new filters.** That would change the sample and is a methods decision for the PI | — |
| Race_other / Religion_other as 0/1, Race_brown from "pardo", ZA race mapping, Condition raw codes, keeping over-65s and foreigners | As in PR #8 | PR #8 |
| BRPT CIPIP quality checks (7 more exclusions) | As in PR #8 | PR #8 |

---

## C. Needs the PI

1. **CN Sex vs Gender swap:** which question's codes are swapped in the Chinese translation (A1a).
2. **BRPT `Condition` codes** `30<`, `30<(2)`, `???`, `New`, `New2`, `NoFTO`: what they mean and how to code them.
3. **`LPSdomains1_*` vs `LPSdomains2_*`:** what each question asks (the text is truncated in the export).
4. **Missing labels:** Industry/Position category names (CN), `Marital` (ID), `War1/2` (RU), and confirmation that `Caste` in IN_HI uses IN_EN's coding.
5. **`HealthProblem_real` / `PsyDiagnosis_real`:** the rules used (A4).
6. **The instrument behind `Psy_CIPIP`,** and approval of the 7 extra BRPT exclusions (PR #8).
7. **The `Ep_X*_Y*` grid** and the unconfirmed acronyms of the additional measures.
8. **Whether second-stage additional measures should get quality checks.**
9. **Confirmation of the assumptions in sections A and B,** especially the `Gender`, `National` and `Education_general` mappings.
