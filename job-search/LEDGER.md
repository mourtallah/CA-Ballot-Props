# Fashion Supply Chain Jobs — Ledger

**Last updated**: 2027-01-01
**Branch**: `claude/fashion-supply-chain-roles-ECO9L`
**Latest commit**: `ce8759c` — Add Backup_Search_URL column with stable career-portal fallbacks

---

## Scope

Fashion / apparel / luxury supply-chain-adjacent roles across **NJ, NYC, and Philadelphia**, capped at **Internship / Entry-Level / Mid-Level** only (no Senior, Director, VP, SVP, C-suite).

SC-adjacent includes: production coordination, logistics, supply chain analysis, allocation, planning, materials, PD coordination, import/export, replenishment, warehouse ops in a fashion context.

---

## Current File

**Path**: `job-search/fashion_supply_chain_jobs_NJ_NYC_PHL_v2.csv`
**Rows**: 54 lines (1 header + 53 data rows)
**Columns**: 23

### Column structure

1. Priority_Tier
2. Company
3. Brand_Division
4. Job_Title
5. City
6. State
7. Region
8. Level
9. Employment_Type
10. Annual_Salary_Low
11. Annual_Salary_High
12. Hourly_Low
13. Hourly_High
14. Min_Experience_Yrs
15. Education_Required
16. Key_Responsibilities
17. Key_Skills
18. Apply_URL
19. Backup_Search_URL *(stable company career-portal search fallback)*
20. Source_Platform
21. Dates_Timeline
22. Perks_Benefits
23. Status_Notes

### Sort order

Priority_Tier 1 → 2 → 3; within each tier: Philadelphia → NJ → NYC.

---

## Counts

### By level

| Level | Count |
|---|---:|
| Internship (Priority 1) | 10 |
| Entry-Level (Priority 2) | 10 |
| Mid-Level (Priority 3) | 33 |
| **Total** | **53** |

### By region

| Region | Count |
|---|---:|
| Philadelphia | 5 |
| New Jersey | 17 |
| NYC | 30 |
| NYC / NJ Hybrid | 1 |

---

## Known Constraints

- **Cloud sandbox blocks outbound HTTP** — direct URL verification from within the sandbox is impossible (curl + WebFetch both return 403 `host_not_allowed`). Only WebSearch routes through a different API and works. Every row carries a `Backup_Search_URL` pointing at the company's stable career-portal search page (pre-filled with the role title) so the row stays useful even when a specific job ID expires.
- **Git branch policy**: only push to `claude/fashion-supply-chain-roles-ECO9L`. Never push to another branch without explicit permission.
- **No pull request** has been opened (do not open one without explicit user ask).

---

## Audit History

| Commit | Summary |
|---|---|
| `077139a` | Initial v2 CSV with 42 roles |
| `b451ab9` | Expanded to 55 roles; removed redundant v1 |
| `c343e8e` | Removed URBN Anthropologie PD & Production Assistant (listing closed 3 years ago per user screenshot) |
| `d5a39ac` | Audited stale/broken listings; removed Primark placeholder row |
| `ce8759c` | Added `Backup_Search_URL` column with stable career-portal fallbacks |

### Notable fixes during audit

- URBN Temporary Part-Time PD & Production Assistant (Philadelphia): removed — listing closed years ago
- Primark NJ/Philadelphia SC & Warehousing Specialist: removed — was a category page, no specific open role
- Burlington intern: corrected salary from $43,680 annual to $21.00/hr; URL updated to direct Workday posting
- Style Theory: updated to job ID 297065
- Capri Holdings: updated to specific Workday job `R_781520`
- Safilo: corrected title to "Junior Supply Planner"
- PVH (multiple): updated to direct `careers.pvh.com` URLs with full slugs
- Salvatore Ferragamo: switched from BeBee aggregator to `ferragamo.com/shop/us/en/sf/work-with-us` direct
- The RealReal (Secaucus + Perth Amboy): switched to pre-filtered location search URLs
- Movado Group PD Coordinator: switched to Workday portal root

---

## Next Steps (if resuming)

Nothing is pending. Reasonable future directions:

1. Open the CSV outside the sandbox (Excel / Google Sheets) and spot-check Apply_URL and Backup_Search_URL columns manually — the only way to verify, since the sandbox network is locked down.
2. Request additional roles in specific niches (footwear only, accessories only, luxury only, beauty-adjacent packaging SC, etc.) or specific sub-locations (Secaucus warehouse cluster, Wayne NJ corporate cluster, etc.).
3. Request re-sort or re-filter (e.g., hide Mid-Level to focus on intern + entry only).
4. Add a status-tracking column (Applied / Interviewing / Rejected) and track the user's applications.
