# deAsra – GST Insights: Stakeholder Presentation & Reference Guide

**Live Dashboard:** https://flame-deasra.shinyapps.io/GST_Insights/  
**Partners:** deAsra Foundation & FLAME University (Pune)  
**Version:** `v1.3` (Last updated: `2026-11-28`)

---

## 1. Executive Summary (The "Elevator Pitch")

**deAsra – GST Insights** is an interactive economic intelligence dashboard built to track India’s formalization, small-business dynamics, tax compliance, inter-state trade, fiscal federalism, and GST Council policymaking using official public datasets.

Unlike generic tax trackers that only report monthly headline revenue, this platform connects **four distinct lenses** in one place:
1. **Who is in the GST system** — turnover slabs, composition taxpayers, legal constitution, female ownership, and state active taxpayer stock (`Small Business`).
2. **Who is outside the GST system** — linking GST records with MoSPI’s Annual Survey of Unincorporated Sector Enterprises (`Enterprise Coverage — ASUSE 2025`) to measure real-world formalization (`4.2%` GST coverage across `8.39 crore` unincorporated enterprises).
3. **How taxpayers behave & trade** — GSTR-1 / GSTR-3B on-time vs. late filing compliance (`Compliance`), intra/inter-state goods movement (`Trade — E-Way Bills`), national revenue ratios (`Revenue`), and state tax-to-GSDP intensity (`State Profiles`).
4. **Why trends shift over time** — embedding **Policy-Change Markers** directly onto time-series charts and indexing 51 GST Council meeting minutes (`Council Tracker` & `Minute Reader`), paired with open, citation-ready downloads (`Data and Methods`).

### Headline Numbers at a Glance (Home Page KPIs)
| KPI Card | Latest Value | Period / Scope | Module Link |
| :--- | :--- | :--- | :--- |
| **Registered Filers (Turnover Data)** | **1.13 Cr** (`1,13,30,245`) | FY 2025-26 (GSTR-3B filers) | Small Business |
| **Net GST Revenue** | **₹1,77,814 Cr** | Mar 2026 | Revenue |
| **E-Way Bills Generated** | **13.99 crore** | Mar 2026 | Trade |
| **India Filing Health (GSTR-3B)** | **91.4%** | Jun 2026 | Compliance |
| **India Avg GST to GSDP** | **4.29%** | FY 2023-24 | State Profiles |
| **ASUSE Enterprise GST Reach** | **4.2%** | Of **8.39 Cr** firms (ASUSE 2025) | Enterprise Coverage |

---

## 2. Recommended 12-Minute Stakeholder Presentation Script

Use this sequence when demoing live to policymakers, researchers, MSME leaders, or funders:

1. **Start on `Home` (1.5 min):**
   - Show the **6 Headline KPI cards** and explain that every card opens its deep-dive module.
   - Point out the interactive **India’s GST Landscape** map at the bottom, showing state-level variation at a glance.
2. **Open `Enterprise coverage (ASUSE)` (`dash10`) via the Home link (2 min):**
   - *Key message:* "Before looking inside GST, only **4.2%** of India’s **8.39 crore** unincorporated businesses are GST-registered—yet GST-registered firms employ substantially more workers and generate higher GVA per worker."
   - Show **Digital & Formalization Profile** (Tab 3) to illustrate how GST registration correlates with internet use, digital payments, Udyam registration, and written bookkeeping.
3. **Jump to `Small Business` (`dash1`) (3 min):**
   - **Turnover Slabs:** Show the core asymmetry—small businesses (`<₹1 Cr`) dominate headcount, while top brackets (`>₹50 Cr` / `>₹500 Cr`) pay the vast majority of cash GST.
   - **Composition Taxpayers:** Highlight the long-term shift from **13.90% in Jun 2020** (`17.12 lakh`) down to **8.11% in Jun 2026** and **7.88% in Aug 2026** (`13.40 lakh`), plus rising quarterly tax per paying composition dealer (`₹11,397` in Jan–Mar 2026), annotated with **policy markers**.
   - **Constitution Split:** Show that **Proprietorships are 77.02%** of active taxpayers (`1.26 Cr` of `1.63 Cr`, Mar 2026) and **79.94%** of cumulative cash filers yet contribute **13.42%** of cash revenue, whereas **Public & Private Limited Companies (~7.0% of taxpayers) contribute 62.96%**—plus **23.53%** of taxpayers have at least one female member.
4. **Move to `Compliance` (`dash4`) & `Trade` (`dash3`) (2.5 min):**
   - On **Compliance**, hit **Play** on the GSTR-3B month slider or hover the **Fiscal Clock** and **Outcome Stack** (`Jul 2017–Jun 2026`) to show how COVID-19 extensions caused temporary due-date dips while overall filing health recovered above `91%`. Point out the dotted orange **Policy-Change Markers** explaining structural jumps.
   - On **Trade**, show how intra-state vs. inter-state E-Way bill volumes (`Jul 2018–Mar 2026`) track real physical goods movement and manufacturing hubs.
5. **Show `Revenue` (`dash2`) & `State Profiles` (`dash5`) (1.5 min):**
   - Point out April financial-year-end settlement peaks (`Indicators` tab), Net/Gross retention (`Ratios` tab), and click Maharashtra / Gujarat / Tamil Nadu on the **State Profiles** Leaflet map to inspect CGST/SGST/IGST composition vs. GSDP.
6. **Close on `Minute Reader` (`dash8`) & `Data and methods` (`dash9`) (1.5 min):**
   - Show how policy markers link directly to GST Council deliberations (Meetings 1–51), click **Chart CSV / Chart PNG** on any chart caption to demonstrate zero-friction citation-ready exports, and open **Data and methods** to show the **Data Dictionary (`195` indicators)**, **Change Log (`v1.0–v1.3`)**, and **Master Package (`.zip`)** (`102,955` rows).

---

## 3. Cross-Cutting Features Across All Pages

### A. Policy-Change Markers on Every Time Series
Seven vertical policy milestones are overlaid automatically (within each chart's visible date window) so stakeholders immediately distinguish policy shifts from organic economic trends:

| Marker Date | Full Label | Short Label | Policy Context |
| :--- | :--- | :--- | :--- |
| `2019-04-01` | Threshold ↑ Rs 40L | Rs 40L Threshold | Goods exemption doubled to ₹40L; Composition ceiling raised to ₹1.5Cr (32nd Council) |
| `2020-04-01` | COVID-19 Lockdown | COVID-19 | Nationwide lockdown & return due-date/late-fee waivers |
| `2020-10-01` | E-invoicing (>₹500Cr) | E-inv >₹500Cr | Mandatory B2B e-invoicing launched for ₹500Cr+ firms |
| `2021-01-01` | QRMP Scheme Launch | QRMP Launch | Quarterly Return Monthly Payment scheme for ≤₹5Cr taxpayers |
| `2023-08-01` | E-invoicing to ₹5Cr | E-inv ₹5Cr | E-invoicing threshold lowered to ₹5Cr+ AATO |
| `2025-04-01` | 2FA Mandatory | 2FA Mandatory | Mandatory Two-Factor Authentication on E-Way Bill / e-Invoice portals |
| `2025-09-01` | Rate Rationalisation (GST 2.0) | GST 2.0 Rates | September 2025 GST rate & cess rationalisation reforms |

### B. Standardized Open-Data & Citation Export Architecture
Every visual and page supports reproducible research workflows:
1. **Per-Chart Exports (in `chart_caption` footer beneath each chart):**
   - **Chart CSV:** Exports exact underlying plotted numbers prepended with `# Title`, `# Unit`, `# As of`, `# Source`, `# Citation`, `# Filters`, and `# Copyright` comment metadata.
   - **Chart PNG:** Generates a publication-ready PNG image stamped with chart title, finding, source, and copyright (`deAsra Foundation & FLAME University`). Supports Plotly charts, `ggiraph` SVG (Compliance Fiscal Clock), and Leaflet maps.
2. **Page Long-Format CSV:** Standardized tidy schema (`dataset`, `sub_section`, `indicator_code`, `indicator`, `geography`, `breakdown_dimension`, `breakdown_category`, `period`, `value`, `unit`, `source`, `status`) available on every data page.
3. **Master Package (in `Data and methods`):** One-click `.zip` containing the full **Master DB (`102,955` rows)**, **Data Dictionary (`195` codes)**, and **Change Log (`v1.0–v1.3`)**.

---

## 4. Detailed Module-by-Module Guide

### Module 0: Home (`home`)
* **Purpose:** Executive landing page summarizing India’s GST ecosystem and routing users to any lens.
* **Key Elements:**
  * 6 interactive KPI tiles (`Turnover Taxpayers`, `Net Revenue`, `E-Way Bills`, `Filing Health`, `GST-to-GSDP`, `ASUSE Coverage`).
  * Interactive national choropleth map (`India’s GST landscape`).
  * 10 section navigation cards covering all dashboards.

---

### Module 1: Small Business (`dash1`)
* **Business Question:** *Who files under GST, how are small firms distributed across turnover slabs and legal structures, and how has the composition scheme evolved?*
* **Coverage:** Turnover slabs (`FY 2019-20` to `FY 2025-26`); Composition annual (`Jun 2019–Aug 2026`), quarterly (`Apr–Jun 2020` to `Jan–Mar 2026`), & state mix (`31 Aug 2026`); Constitution split (`31 Mar 2026` & cumulative to `30 Jun 2026`); State active taxpayer stock (`Jun 2023–Aug 2026`).
* **Sub-Tabs:**
  1. **Turnover Slabs:**
     * *Controls:* Metric toggle (`Taxpayers`, `Avg Invoices`, `Cash Paid (Cr)`), Fiscal Year dropdown (`FY 2019-20` to `FY 2025-26`).
     * *Outputs:* 4 KPI cards (`Total Taxpayers`, `Total Cash Paid`, `>₹50Cr Taxpayers Share`, `>₹50Cr Cash Share`), horizontal bar chart across 20 slabs (`Upto 5 Lakhs` to `Above 500 Crores`), and sortable `DT` detail table.
     * *Talking Point:* Highlight the sharp Pareto concentration—firms above ₹50 crore make up only `1.4%` of filers (`79,873` + `63,963` + `16,194` out of `1.13 Cr`) yet account for **71.2%** (`5.78% + 15.14% + 50.29%`) of all cash GST paid in FY 2025-26.
  2. **Composition Taxpayers:**
     * *KPIs:* Latest Composition Share (`7.88%`, Aug 2026 vs `13.90%` in Jun 2020), Active Composition Count (`13.40 L`), Quarterly Cash Tax Paid (`₹802 Cr` in Q4 FY26; avg `₹11,397` per paying GSTIN), Highest-Share State (`Andhra Pradesh` at `17.20%`).
     * *Charts (with Policy Markers):*
       * `Composition Taxpayers & Share of Active Base (2019–2026)`: Dual-axis bar + line showing structural decline from `17.12 L (13.90%)` to `13.40 L (7.88%)`.
       * `Quarterly Composition Returns & Cash Tax Paid (FY21–FY26)`: Shows returns declining (`13.97 L → 8.73 L`) even as quarterly tax paid doubled (`₹368 Cr → ₹802 Cr`) and nil-filer share fell.
       * `State-wise Composition Taxpayers & Active Base Mix (as on 31 Aug 2026)`: Switch between `Share (%)` and `Count (Lakh)` across states + full 39-row registration-type table (`Normal`, `Composition`, `ISD`, `Casual`, `TCS`, `TDS`, `NR/OIDAR/UIN`, `Total`).
  3. **Constitution Split:**
     * *KPIs:* Registered Base (`1.63 Cr`, Mar 2026), Proprietorship Share (`77.02%`), Pvt & Public Co. Cash Collection Share (`62.96%`), Taxpayers with ≥1 Female Member (`23.53%`; All-female: `15.44%`).
     * *Charts:*
       * `Share of Taxpayers vs. Share of Cash GST Collection`: Contrasts Proprietorships (`79.94%` of cash-paying taxpayers vs `13.42%` of collections) with Public/Private Limited Companies (`6.96%` vs `62.96%`).
       * `Female Representation by Constitution of Business (Mar 2026)`: Compares `≥1 Female Member (%)` (over `50%` in LLPs and Pvt Ltds) vs `All Female Members (%)` (`18.61%` in Proprietorships).
       * Full 16-constitution table combining Mar 2026 registrations, gender splits, and Jun 2026 cumulative cash revenue.
  4. **Registrations & Cash/ITC Scope:**
     * *Chart & Table:* `State-wise Net Change in Active GST Taxpayers (Jun 2025 to Aug 2026)` toggleable by `Net % Change` or `Net Taxpayer Gain (Count)`, plus multi-snapshot table (`Jun 2023`, `Jun 2024`, `Jun 2025`, `Jul 2026`, `Aug 2026`).
     * *Scope Caution Box:* Clearly documents why gross monthly Cancellations/New Registrations and Cash-vs-ITC liability splits await raw GSTN spreadsheets (see Section 5).
* **Sources:** GSTN "Years of GST", GSTN `9 Years of GST` (Jun 2026), GSTN `REGISTRATION.xlsx` (`31 Aug 2026` & Gender Based Analysis `31 Mar 2026`).

---

### Module 2: Compliance (`dash4`)
* **Business Question:** *Are registered taxpayers filing returns consistently—and are they filing by the statutory due date?*
* **Coverage:** Monthly / quarterly return periods from **`Jul 2017` to `Jun 2026`** across `GSTR-1` and `GSTR-3B`, All India + all States/UTs.
* **Controls:** Dataset (`GSTR-1` / `GSTR-3B`), State selector, Measure (`Filing health` vs `On-time share`), animated **Month Slider** (`Play` button).
* **Visuals:**
  * **GSTR Filing Compliance Fiscal Clock (`clock`, `girafeOutput`):** Circular polar timeline highlighting seasonal/annual due-date discipline and policy-date hover milestones.
  * **Eligible Taxpayer Filing Outcomes Over Time (`comp`, `plotlyOutput`):** Stacked area/series decomposing eligible filers into **On-Time**, **Late**, and **Not Filed**—overlaid with **Policy-Change Markers** and a black vertical cursor synced to the Month Slider.
* **Caveat:** Due dates were extended during COVID-19 waves (2020–2021), depressing measured "on-time" rates in those months even when returns arrived later; recent months naturally show lower cumulative totals as late filings continue arriving.

---

### Module 3: Trade — E-Way Bills (`dash3`)
* **Business Question:** *How is physical goods movement evolving nationally and across states—locally (intra-state) vs. across borders (inter-state)?*
* **Coverage:** Monthly from **`Jul 2018` to `Mar 2026`**, All India & 36+ States/UTs.
* **Sub-Tabs:**
  1. **India at a glance:**
     * National trend (`eway_trend_nat`) tracking **Intra-State** vs **Inter-State** E-Way bills or assessable values, shaded with COVID-19 lockdown bands and overlaid with **Policy-Change Markers** (notably Mandatory `2FA` in Apr 2025 and `GST 2.0` in Sep 2025).
     * Top States bar comparison (`eway_top_states`).
  2. **State map explorer:**
     * Interactive metric selector (`eway_met`: E-Way bill counts, assessable values in `₹ Crore`, suppliers generating bills, intra vs. inter-state shares).
     * Choropleth `eway_map`, state time-series `eway_trend_st` (with policy markers), and indexed growth tracker `eway_index_st` (with policy markers).
* **Caveat:** State-level outward vs. inward E-Way bills overlap nationally if summed naively; E-Way bills track consignments above statutory value thresholds (typically ₹50,000), not all services or exempt goods.

---

### Module 4: Enterprise Coverage — ASUSE 2025 (`dash10`)
* **Business Question:** *What share of India’s real-world unincorporated economy is inside the GST net, and how do GST-registered micro/small firms differ from unregistered ones?*
* **Coverage:** MoSPI ASUSE 2025 survey (`8.39 Cr` enterprises nationally) linked with latest GSTN eligible GSTR-3B counts (`Jun 2026`).
* **Global Filters:** Survey Round (`cov_round`), State/UT (`cov_state`), Breakdown (`Sector`: Rural/Urban, `Enterprise Type`: OAE vs Hired-worker, `Worker Size`, `Industry Group`, `Ownership`).
* **Sub-Tabs:**
  1. **Coverage, Size & Productivity:**
     * KPI strip + 3 comparative charts: **GST Registration Share (%)** (`cov_share`), **Average Workers per Enterprise** (`cov_wpe`, Registered vs Unregistered), and **Annual GVA per Worker** (`cov_gva`), plus summary `DT` table (`cov_tbl`).
     * *Talking Point:* Only **4.2%** of unincorporated firms have GSTINs, but registered firms employ more workers and exhibit higher productivity (GVA/worker).
  2. **State-by-State Coverage & GST Reach:**
     * Interactive Leaflet map (`cov_state_map`) + ranked bar chart (`cov_state_bar`) comparing **ASUSE GST Coverage (%)** vs **Eligible GSTR-3B Taxpayers per 1,000 Unincorporated Enterprises** (`gst_per_1000_ent`).
  3. **Digital & Formalization Profile:**
     * Grouped horizontal bars (`cov_form_chart`) comparing GST-registered vs. unregistered firms across digital & accounting practices (Internet usage, Digital payments, Udyam/other registrations, Maintaining written books of account).

---

### Module 5: Revenue (`dash2`)
* **Business Question:** *How much gross and net GST revenue is India collecting, how much is refunded, and what is the mix across CGST, SGST, IGST, and Cess?*
* **Coverage:** Monthly from **`Apr 2023` to `Mar 2026`** (plus pre-GST subsumed revenue state baseline).
* **Sub-Tabs:**
  1. **Indicator Values:** Interactive indicator selector (Total Gross, Domestic/Import CGST/SGST/IGST/Cess, Refunds, Net Revenue) across **Timeline** (with FY bands, min/max callouts, and **Policy-Change Markers**), **Year Race** (FY-over-FY seasonal overlay highlighting April peaks), **Heatmap Calendar**, and **Table**.
  2. **YoY Growth:** **Growth Bars** (with **Policy-Change Markers**), **Growth Heatmap**, **Who Grew Fastest?** ranking across components, and **Table**.
  3. **Ratios:** **Net / Gross retention ratio** by tax head (`CGST`, `SGST`, `IGST`, `Cess`), **Imports share in Gross**, and **Export IGST refund ratios** across **Trend Over Time** (with policy markers), **Comparison: Net/Gross**, **Heatmap**, and **Table**.
  4. **Share in Net Revenue:** Hierarchical **Sunburst Breakdown** (`CGST`, `SGST`, `IGST Domestic/Imports`, `Cess Domestic/Imports`), **Over Time** area/bar composition (with policy markers), and **Table**.
  5. **Pre-GST Revenue:** State-wise historical baseline of taxes subsumed into GST prior to July 2017.

---

### Module 6: State Profiles (`dash5`)
* **Business Question:** *Which states drive domestic GST collections, and how does each state's GST collection compare to the size of its economy (GSDP)?*
* **Coverage:** State-wise GST Collection (`FY 2025-26`) paired with official State GSDP (`FY 2023-24`); India average = **`4.29%`**.
* **Visuals:**
  * Interactive **Leaflet India Map (`d5_map`)** + State Spotlight selector (`d5_state`) showing **GST as % of GSDP**, **Total Collection (₹ Cr)**, **CGST/SGST/IGST mix bar (`d5_mix_spotlight`)**, and **IGST share**.
  * **Who contributes (`d5_tree`)**: Hierarchical treemap of state revenue concentration.
  * **Data table (`d5_tbl`)**: Full sortable comparison across all states/UTs + static PNG/CSV downloads.
* **Caveat:** Domestic GST is booked at the state of registration (head-office / origin-hub effect), so corporate headquarters states (e.g., Maharashtra, Haryana, Karnataka) appear higher relative to local GSDP. State GSDP denominator is `FY 2023-24`.

---

### Module 7: Council Tracker (`dash6`)
* **Business Question:** *What are the latest news headlines, GST Council updates, CBIC directives, and policy research debates happening now?*
* **Visuals:** Live-parsed **Media & Council Feeds** across 3 pill tabs (`Latest Headlines`, `GST Council Desk`, `CBIC & Portal Directives`) with keyword filtering and item-count selector (`5` to `20`), paired with **Policy & Economic Research** links and external repository shortcuts.

---

### Module 8: Minute Reader (`dash8`)
* **Business Question:** *How has the GST Council’s focus on small businesses, rate slabs, and state issues evolved across official meeting minutes?*
* **Coverage:** Published GST Council Minutes (**Meetings 1 to 51**, 2016–2023).
* **Sub-Tabs:**
  1. **GST Council Minute Reader:** Full interactive HTML reader (`www/GST Council Minute Reader.html`) embedded directly inside the app.
  2. **Council Analytics:**
     * `d8_ca_sb`: Small-business & MSME speaker turns over meetings (showing spikes at Meeting 29 MSME review & Meeting 32 threshold hikes, mapped with **Policy-Change Markers**).
     * `d8_ca_states`: Which states raise small-business concerns most frequently.
     * `d8_ca_terms`: Top recurring terms across Council deliberations.
  3. **Native Explorer:** Filterable **Decisions** table (`d8_decisions_tbl`, filter by Meeting Number & Decision Category + download) and **GST Council Theme Heatmap** (`d8_heatmap_plot`).

---

### Module 9: Research & Literature (`dash7`)
* **Business Question:** *What empirical studies back up the patterns observed in the dashboard?*
* **Visuals:** Interactive searchable `DT` repository (`d7_literature_table`) of **15 curated studies** from **Deloitte, PwC, NIPFP, RBI, NCAER, PRS India, IMF, World Bank, Indian Economic Review, CSEP, and deAsra Foundation**, covering Revenue Buoyancy, MSME Compliance & Bunching, E-Invoicing, ITC Distortions, and Fiscal Federalism.

---

### Module 10: Data and Methods (`dash9`)
* **Business Question:** *Where does every metric come from, what are the exact definitions and units, and how can an analyst download everything in one package?*
* **Sub-Tabs:**
  1. **Data Dictionary (`d9_dict`):** Searchable table of **`195` unique `indicator_code`s** across all 7 datasets (Code, Indicator, Unit, Definition, Source, Periodicity) + **Download Data Dictionary (CSV)**.
  2. **Change Log (`d9_changelog`):** Versioned audit trail (`v1.0` through `v1.3`) + **Download Change Log (CSV)**.
  3. **Download full database:**
     * **Download Master DB (CSV):** **`102,955` standardized rows × `13` columns** covering Compliance (`58,968`), Trade (`31,608`), ASUSE (`6,389`), Revenue (`2,946`), Small Business (`2,230`), Council Minutes (`576`), and State Profiles (`238`) with **0 undocumented indicator codes**.
     * **Download Master Package (`.zip`):** Bundles Master DB CSV + Data Dictionary CSV + Change Log CSV into a single archive.

---

## 5. Honest Data Scope & Roadmap (Answers to Tough Stakeholder Questions)

When stakeholders ask about metrics **not yet shown as charts**, use these exact verified explanations:

1. **"Where is the Cash vs. Input Tax Credit (ITC) payment share by turnover slab?"**
   * *Answer:* Official GSTN turnover-slab releases currently report **Electronic Cash Ledger payments only** (`₹16.61 lakh crore` in FY 2025-26 across slabs) and do not publish slab-wise ITC utilization in the public CSVs. Rather than estimating ITC shares, we label Cash Paid explicitly and reserve a slot in `Small Business` Tab 4 for when GSTN releases Cash-vs-ITC ledger tables.
2. **"Can we see monthly gross New Registrations vs. Cancellations & Revocations by state?"**
   * *Answer:* Published GSTN spreadsheets (`REGISTRATION.xlsx`) report **net active taxpayer stock** by state and registration type (`1.70 Cr` as on `31 Aug 2026`). While GSTN’s `9 Years of GST` report shows national monthly bars for Apr 2024–Jun 2026 (noting Rule 14A in Nov 2025), no underlying state/monthly table is published in Excel/CSV. Tab 4 of `Small Business` therefore reports verified **Net Active Stock Change** (`Jun 2023 – Aug 2026`) without guessing gross inflows/outflows.
3. **"Why don't ASUSE enterprise counts (`8.39 Cr`) match active GST taxpayers (`1.70 Cr`)?"**
   * *Answer:* ASUSE 2025 covers **unincorporated non-agricultural enterprises** (excluding Companies, LLPs, and formal public entities), whereas GST active registrations include companies, public sector units, TDS/TCS deductors, and multi-state GSTINs of the same PAN. That is why ASUSE shows `4.2%` GST coverage among unincorporated firms, while `Small Business` profiles the full `1.70 Cr` GST-registered universe.
4. **"Why is State GST-to-GSDP using FY 2023-24 GSDP against FY 2025-26 GST?"**
   * *Answer:* Official comparable state GSDP series in the dataset run through `FY 2023-24`, which is clearly documented in both UI notes and `DATA_DICT`. Additionally, IGST/CGST collections reflect place of registration rather than final consumption in some hub states.

---

*Prepared for deAsra Foundation & FLAME University stakeholder presentations — aligned directly with deployed app `dAsraDB.R` (`v1.3`).*
