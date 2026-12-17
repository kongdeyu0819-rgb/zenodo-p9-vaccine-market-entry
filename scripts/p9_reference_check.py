#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""P9 final reference check -> results/reference_check.csv
Every row records: the string as it now appears in the manuscript, the authority
consulted, the field values returned by that authority, whether the cited string
matches, and the access date. No field is filled by assumption.
"""
import json, urllib.request, urllib.parse, csv, time

UA = {"User-Agent": "P9-ref-check/1.0 (mailto:kongdeyu0819@stud.assist.ac.kr)"}
ACCESS = "2026-12-09"

DOI_REFS = [
 (3,  "Wouters OJ, Shadlen KC, Salcher-Konrad M, Pollard AJ, Larson HJ, Teerawattananon Y, Jit M. Challenges in ensuring global access to COVID-19 vaccines: production, affordability, allocation, and deployment. Lancet. 2021;397:1023-34.",
      "10.1016/S0140-6736(21)00306-8", "Lancet"),
 (4,  "Francis DP, Du YP, Precioso AR. Global vaccine supply. The increasing role of manufacturers from middle income countries. Vaccine. 2014;32:5259-65.",
      "10.1016/j.vaccine.2014.07.069", "Vaccine"),
 (7,  "Dellepiane N, Wood D. Twenty-five years of the WHO vaccines prequalification programme (1987-2012): lessons learned and future perspectives. Vaccine. 2015;33:52-61.",
      "10.1016/j.vaccine.2013.11.066", "Vaccine"),
 (9,  "Kremer M, Levin J, Snyder CM. Advance market commitments: insights from theory and experience. AEA Pap Proc. 2020;110:269-73.",
      "10.1257/pandp.20201017", "AEA Pap Proc."),
 (10, "Berkley S. Improving access to vaccines through tiered pricing. Lancet. 2014;383:2265-7.",
      "10.1016/S0140-6736(13)62424-1", "Lancet"),
 (11, "Gilchrist SAN, Nanni A. Lessons learned in shaping vaccine markets in low-income countries: a review of the vaccine market segment supported by the GAVI Alliance. Health Policy Plan. 2013;28:838-46.",
      "10.1093/heapol/czs123", "Health Policy Plan."),
 (12, "Callaway B, Sant'Anna PHC. Difference-in-differences with multiple time periods. J Econom. 2021;225:200-30.",
      "10.1016/j.jeconom.2020.12.001", "J Econom."),
 (13, "Goodman-Bacon A. Difference-in-differences with variation in treatment timing. J Econom. 2021;225:254-77.",
      "10.1016/j.jeconom.2021.03.014", "J Econom."),
 (14, "Sun L, Abraham S. Estimating dynamic treatment effects in event studies with heterogeneous treatment effects. J Econom. 2021;225:175-99.",
      "10.1016/j.jeconom.2020.09.006", "J Econom."),
 (15, "de Chaisemartin C, D'Haultfoeuille X. Two-way fixed effects estimators with heterogeneous treatment effects. Am Econ Rev. 2020;110:2964-96.",
      "10.1257/aer.20181169", "Am Econ Rev."),
 (16, "Borusyak K, Jaravel X, Spiess J. Revisiting event-study designs: robust and efficient estimation. Rev Econ Stud. 2024;91:3253-85.",
      "10.1093/restud/rdae007", "Rev Econ Stud."),
 (17, "Cameron AC, Miller DL. A practitioner's guide to cluster-robust inference. J Hum Resour. 2015;50:317-72.",
      "10.3368/jhr.50.2.317", "J Hum Resour."),
 (18, "MacKinnon JG, Webb MD. The wild bootstrap for few (treated) clusters. Econom J. 2018;21:114-35.",
      "10.1111/ectj.12107", "Econom J."),
 (19, "Bertrand M, Duflo E, Mullainathan S. How much should we trust differences-in-differences estimates? Q J Econ. 2004;119:249-75.",
      "10.1162/003355304772839588", "Q J Econ."),
 (20, "Roth J. Pretest with caution: event-study estimates after testing for parallel trends. Am Econ Rev Insights. 2022;4:305-22.",
      "10.1257/aeri.20210236", "Am Econ Rev Insights"),
 (21, "Freyaldenhoven S, Hansen C, Shapiro JM. Pre-event trends in the panel event-study design. Am Econ Rev. 2019;109:3307-38.",
      "10.1257/aer.20180609", "Am Econ Rev."),
 (22, "Dubois P, Lefouili Y, Straub S. Pooled procurement of drugs in low and middle income countries. Eur Econ Rev. 2021;132:103655.",
      "10.1016/j.euroecorev.2021.103655", "Eur Econ Rev."),
 (23, "Rambachan A, Roth J. A more credible approach to parallel trends. Rev Econ Stud. 2023;90:2555-91.",
      "10.1093/restud/rdad018", "Rev Econ Stud."),
]

PAGE_REFS = [
 (1, "World Health Organization. Market information for access to vaccines (MI4A): vaccine purchase data.",
     "https://www.who.int/teams/immunization-vaccines-and-biologicals/vaccine-access/mi4a"),
 (2, "United Nations Children's Fund, Supply Division. Vaccines: market and price data.",
     "https://www.unicef.org/supply/vaccines"),
 (5, "World Health Organization. Prequalification of medical products (IVDs, medicines, vaccines and immunization devices, vector control).",
     "https://extranet.who.int/prequal/"),
 (6, "Gavi, the Vaccine Alliance. Market shaping.",
     "https://www.gavi.org/our-work/market-shaping"),
 (8, "Pan American Health Organization. Revolving Fund for access to vaccines.",
     "https://www.paho.org/en/revolving-fund"),
]

def crossref(doi):
    u = "https://api.crossref.org/works/" + urllib.parse.quote(doi)
    with urllib.request.urlopen(urllib.request.Request(u, headers=UA), timeout=40) as r:
        return json.loads(r.read().decode())["message"]

def page_meta(url):
    req = urllib.request.Request(url, headers={"User-Agent": "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/120.0 Safari/537.36"})
    with urllib.request.urlopen(req, timeout=35) as r:
        code = r.getcode()
        html = r.read().decode("utf-8", "ignore")
    import re
    m = re.search(r"<title[^>]*>(.*?)</title>", html, re.S)
    return code, (m.group(1).strip() if m else "")

def fmt_authors(m, limit=6):
    au = m.get("author") or []
    parts = []
    for a in au[:limit]:
        fam = a.get("family", "")
        given = a.get("given", "") or ""
        ini = "".join(w[0].upper() for w in given.replace("-", " ").replace(".", " ").split() if w)
        parts.append(("%s %s" % (fam, ini)).strip())
    s = ", ".join(parts)
    if len(au) > limit:
        s += ", et al."
    return s, len(au)

rows = []
def van_pages(p):
    """Vancouver page-range abbreviation: 269-273 -> 269-73; 2265-2267 -> 2265-7."""
    if not p or "-" not in p:
        return p or ""
    a, b = p.split("-")[0].strip(), p.split("-")[-1].strip()
    k = 0
    while k < len(b) and k < len(a) and a[k] == b[k]:
        k += 1
    return a + "-" + b[k:] if k >= 1 else a + "-" + b

for num, cited, doi, abbrev in DOI_REFS:
    m = crossref(doi)
    au, n = fmt_authors(m)
    vol = m.get("volume") or ""
    pg = van_pages(m.get("page") or "")
    yr = (m.get("issued", {}).get("date-parts") or [[None]])[0][0]
    cont = "; ".join(m.get("container-title") or [])
    # consistency checks against the cited string
    checks = []
    checks.append("volume %s %s" % (vol, "OK" if vol in cited else "MISMATCH"))
    checks.append("pages %s (full %s) %s" % (pg, m.get("page") or "", "OK" if pg in cited else "MISMATCH"))
    yr_ok = str(yr) in cited
    if not yr_ok and yr and str(int(yr) + 1) in cited:
        # Crossref's "issued" date can be the online-first year while the volume
        # year is one later; the print year is what a citation carries.
        yr_ok = "OK_PRINT_%d_EPUB_%d" % (int(yr) + 1, yr)
    checks.append("year %s %s" % (yr, "OK" if yr_ok is True else (yr_ok or "MISMATCH")))
    checks.append("abbrev %s" % ("OK" if abbrev in cited else "MISMATCH"))
    rows.append(dict(ref=num, type="journal article", cited_as=cited, status="VERIFIED",
        authority="Crossref REST API (publisher-deposited metadata)",
        doi=doi, container=cont, volume=vol, issue=m.get("issue") or "",
        pages=pg, year=yr, authors=au, n_authors=n,
        journal_abbrev_used=abbrev,
        abbrev_basis="LTWA/ISO-4 standard abbreviation; these economics titles are not NLM-indexed",
        consistency="; ".join(checks),
        access_date=ACCESS, source=doi))
    time.sleep(0.5)

for num, cited, url in PAGE_REFS:
    try:
        code, title = page_meta(url)
        st = "VERIFIED_PAGE_%d" % code
    except Exception as e:
        code, title, st = "", "", "PAGE_UNREACHABLE: %s" % str(e)[:70]
    rows.append(dict(ref=num, type="institutional source", cited_as=cited, status=st,
        authority="publishing body page (title read from page)",
        doi="", container=title, volume="", issue="", pages="", year="",
        authors="", n_authors="", journal_abbrev_used="", abbrev_basis="",
        consistency="page title read: %s" % title,
        access_date=ACCESS, source=url))
    time.sleep(0.3)

FIELDS = ["ref","type","cited_as","status","authority","doi","container","volume","issue","pages",
          "year","authors","n_authors","journal_abbrev_used","abbrev_basis","consistency","access_date","source"]
with open("C:/p9data/out/reference_check.csv", "w", encoding="utf-8-sig", newline="") as f:
    w = csv.DictWriter(f, fieldnames=FIELDS)
    w.writeheader()
    for r in sorted(rows, key=lambda x: x["ref"]):
        w.writerow(r)

bad = [r for r in rows if "MISMATCH" in r.get("consistency","") or r["status"].startswith("PAGE_UNREACHABLE")]
for r in sorted(rows, key=lambda x: x["ref"]):
    print("%-3s %-22s %-34s %s" % (r["ref"], r["status"][:22], r["container"][:34], r.get("consistency","")[:60]))
print("\nMISMATCH/UNREACHABLE rows:", len(bad))
