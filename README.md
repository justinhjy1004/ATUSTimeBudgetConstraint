# TODO as of 25th of October

1. Add DVD column on which part is which
2. Why 5 categories and not 10 as in the DVD?
3. Empirical section on regression results. What are some of the things we found. What are interesting, what conforms to expectations and what does not.
4. Comparison with values in DVD with regression for overview. 
5. Spousal Employment?
6. Add children covariates
7. 




## ATUS Activity Groupings vs. *The Dollar Value of a Day* (DVD 2023)

Our activity classification schema (`act`) maps 6-digit Bureau of Labor Statistics (BLS) American Time Use Survey (ATUS) lexicon codes into six functional groups. When benchmarking or reconciling our figures against Expectancy Data's *The Dollar Value of a Day: 2023 Dollar Valuation* (DVD), note the following structural and code-level differences:

### 1. Structural & Granularity Differences
* **Inside Housework (`0201xx` & `0202xx`):** Combines DVD's *Inside Housework* (Table 386) and *Food Cooking & Clean-up* (Table 387) into a single category. All 9 underlying ATUS codes are captured, differing only in aggregation level.
* **Errands:** Consolidates four separate DVD *Household Production* subgroups into one unified category: *Household Management* (Table 389), *Shopping* (Table 390), *Obtaining Services* (Table 391), and *Travel for Household Activity* (Table 392).
* **Care-Related Travel:** Folds care travel directly into the respective care categories—assigning child-related travel (`180381`, `180801`) to `Childcare` and adult-related travel (`180382`, `180399`) to `Adultcare`—whereas DVD isolates all household care travel into *Travel - Caring for and Helping Household Members* (Table 396).
* **Household Scope (`03xxxx` vs. `04xxxx`):** Restricts care categories strictly to household members (`03xxxx`). DVD's broader *Caring and Helping* major category also includes care and travel for non-household members (`04xxxx` and `1804xx`, Tables 395 & 397).

### 2. Codes Present in DVD but Omitted from Our Groupings
* **Lawn & Garden Maintenance (`Maintenance` vs. DVD Table 388):** Excludes `020501` (lawn, garden, and houseplant care), `020502` (ponds, pools, and hot tubs), and `020599` (lawn and garden, n.e.c.).
* **Service Waiting Times (`Errands` vs. DVD Tables 389 & 391):** Excludes `080602` (waiting associated with purchasing/selling real estate) and `090502` (waiting associated with vehicle maintenance or repair services).
* **Education-Related Calls (`Work and Studies` vs. DVD Table 411):** Excludes `160103` (telephone calls to/from education services providers).


I think it makes sense for me to add (1) and (2). 