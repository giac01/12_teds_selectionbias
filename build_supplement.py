#!/usr/bin/env python3
"""
Builds a single combined HTML supplement by extracting specific sections
from already-rendered Quarto HTML files. No R code is re-run.

Usage: python3 build_supplement.py
Output: 0_supplement.html (in the same directory)
"""

from bs4 import BeautifulSoup
from pathlib import Path
import re

BASE_DIR = Path(__file__).parent

# ---------------------------------------------------------------------------
# CONFIGURATION
# Each entry is either:
#   ("heading", "Heading text", level)                           -- inserts an <h1>/<h2>/<h3>
#   ("section", "file.html", "section-id", "TOC label")         -- embeds a section by ID
#   ("image",   "path/to/image.png", "Caption", "TOC label")    -- embeds an image with caption
#   ("note", "Some HTML note text")                              -- inserts a styled note box
#   ("link", "anchor-id", "TOC label")                           -- TOC-only link to an anchor already embedded
#                                                                   by an earlier "section" (e.g. a subsection)
# ---------------------------------------------------------------------------
STRUCTURE = [
    ("section", "99_preregistration_changes.html", "quarto-document-content", "Pre-registration Changes"),

    ("heading", "Descriptive Statistics", 1),
    ("section", "11_descriptives.html", "descriptive-statistics-all-study-variables", "Study Variables"),
    ("section", "11_descriptives.html", "participant-ages-at-each-timepoint", "Participant Ages"),
    ("section", "11_descriptives.html", "maternal-education-distribution", "Maternal Education"),
    ("section", "11_descriptives.html", "longitudinal-patterns-of-participation-in-teds", "Longitudinal Participation Patterns"),

    ("heading", "Research Question 1: Predictors of Attrition", 1),
    ("section", "1_rq1_predictors_of_participation.html", "full-list-of-imputation-variables-rq1", "Variables in Imputation Model"),
    ("section", "1_rq1_predictors_of_participation.html", "twin-level-logistic-regression-coefficients", "Logistic Regression Coefficients"),
    ("section", "1_rq1_predictors_of_participation.html", "rq1-marginal-effects-of-maternal-education-on-participation", "Education Marginal Effects Plot"),
    ("section", "1_rq1_predictors_of_participation.html", "rq1-marginal-effects-of-ethnicity-on-participation", "Ethnicity Marginal Effects Plot"),

    ("heading", "Research Question 2: Bias Introduced by Attrition", 1),
    ("heading", "Toddlerhood Outcomes - Attritioned vs Original Estimates (Bias)", 2),
    ("section", "2_rq2_results.html", "effect-of-attritioning-on-sample-sizes", "Sample Sizes"),
    ("link", "sample-size-table", "Sample Size Table"),  # subsection of the section above
    ("section", "2_rq2_results.html", "toddlerhood-outcomes-means-smds-and-variances", "Means and Variances"),
    ("section", "2_rq2_results.html", "plot-changes-in-correlations", "Correlation Changes Plot"),
    ("section", "2_rq2_results.html", "toddlerhood-outcomes-correlations", "Correlations"),
    ("section", "2_rq2_results.html", "toddlerhood-outcomes-ace-estimates-and-differences", "ACE Estimates"),
    ("section", "2_rq2_results.html", "effect-of-attrition-on-the-variance-of-maternal-education", "Variance of Maternal Education"),

    # Means/variances/correlations for adolescent outcomes + polygenic scores
    # (manuscript Fig 3c/d and Fig 4) come from 14_pgs_B_results. ACE
    # estimates were not re-run with PGS, so they still come from 6_rq6_2_results.
    ("heading", "Adolescent Outcomes and Polygenic Scores - Attritioned vs Original Estimates (Bias)", 2),
    ("section", "14_pgs_B_results.html", "sample-sizes", "Sample Sizes"),
    ("section", "14_pgs_B_results.html", "table-standardised-mean-differences-and-variance-changes", "Means and Variances"),
    ("section", "14_pgs_B_results.html", "table-all-correlation-changes", "Correlations"),
    ("section", "14_pgs_B_results.html", "number-of-significant-correlation-changes", "Number of Significant Correlation Changes"),
    ("section", "6_rq6_2_results.html", "adolescent-outcomes-attritioned-vs.-original-ace-estimates", "ACE Estimates"),

    # Twin correlations (Reviewer 1, R1-S2): toddlerhood and adolescent outcomes,
    # from 17_twincor_B_results (not pre-registered).
    ("heading", "Twin Correlations (MZ and DZ) - Attritioned vs Original Estimates (Bias)", 2),
    ("section", "17_twincor_B_results.html", "twin-correlation-change", "Change in Twin Correlations"),

    # RQ3 (manuscript Fig 5) comes from 16_method_comparison (quickpred
    # imputation); imputation diagnostics from 15_quickpred_5_imputation_diagnostics.
    ("heading", "Research Question 3: Evaluating methods for correcting attrition bias", 1),
    ("heading", "Imputation Model", 2),
    ("section", "16_method_comparison.html", "auxiliary-variables-selected-by-quickpred", "Auxiliary Variables Selected by quickpred"),
    ("section", "15_quickpred_5_imputation_diagnostics.html", "fmi-of-change-statistics", "Fraction of Missing Information"),
    ("heading", "Bias of Unadjusted, Weighted and Imputed Estimates", 2),
    ("section", "16_method_comparison.html", "bias-by-parameter-unadjusted-weighting-and-imputation", "Bias by Parameter"),
    ("section", "16_method_comparison.html", "ace-estimates", "ACE Estimates"),
    ("heading", "Impact of Imputation Method (Inclusive vs quickpred)", 2),
    ("section", "15_quickpred_5_imputation_diagnostics.html", "convergence-check", "Imputation Convergence"),
    ("section", "16_method_comparison.html", "head-to-head-imputation-quickpred-vs-imputation-inclusive", "quickpred vs Inclusive Imputation"),
    # Follow-up: can weighting/imputation remove the attenuation of the Y12
    # cognitive ability x EA PGS correlation (Y26 web test)? From 18_6_results.
    ("heading", "Correcting the Cognitive Ability × Educational Attainment PGS Correlation", 2),
    ("section", "18_6_results.html", "main-results-bias-by-method", "Bias by Method"),

    ("heading", "Discussion", 1),
    ("section", "11_descriptives.html", "relationship-between-maternal-education-and-child-outcomes", "Maternal Education & Child Outcomes"),
    ("section", "2_rq2_results.html", "distribution-of-maternal-education-full-sample-vs.-y26-webtest-participants", "Maternal Education Distribution"),
]

# ---------------------------------------------------------------------------


def load_soup(filename: str, cache: dict) -> BeautifulSoup:
    if filename not in cache:
        path = BASE_DIR / filename
        if not path.exists():
            raise FileNotFoundError(f"HTML file not found: {path}")
        with open(path, "r", encoding="utf-8") as f:
            cache[filename] = BeautifulSoup(f.read(), "html.parser")
    return cache[filename]


def extract_section(soup: BeautifulSoup, section_id: str) -> str:
    el = soup.find(id=section_id)
    if el is None:
        return f'<div class="missing-section"><em>Section not found: #{section_id}</em></div>'
    # Quarto wraps content in <section>; return the whole element
    return str(el)


def shift_headings(html: str, target_level: int) -> str:
    """Shift all headings in an extracted section so its top heading sits at
    target_level (e.g. one level below the supplement heading it is nested under).
    Relative levels within the section are kept; levels are clamped to 1-6."""
    soup = BeautifulSoup(html, "html.parser")
    headings = soup.find_all(re.compile(r"^h[1-6]$"))
    if not headings:
        return html
    shift = target_level - min(int(h.name[1]) for h in headings)
    if shift == 0:
        return html
    for h in headings:
        h.name = f"h{min(max(int(h.name[1]) + shift, 1), 6)}"
    return str(soup)


def postprocess(body_html: str) -> str:
    """Final pass over the assembled body:
    1. Wrap every plot in a link that opens it at full size in a new tab.
       Quarto embeds plots as base64 data URIs, which browsers won't open as a
       top-level link, so those links are handled by the FULLSIZE_JS click
       handler (converts the data URI to a blob URL). Plain file images link
       directly to the file.
    2. Rewrite in-page anchor links (#id) whose target was not extracted into
       the supplement so they point to the section in the source HTML file
       instead (avoids dead links)."""
    soup = BeautifulSoup(body_html, "html.parser")

    for img in soup.find_all("img"):
        if img.find_parent("a") is not None:
            continue  # already linked
        src = img.get("src", "")
        is_data = src.startswith("data:")
        link = soup.new_tag(
            "a",
            href="#" if is_data else src,
            target="_blank",
            title="Click to open full-size image in a new tab",
        )
        link["class"] = ["fullsize-link"]
        img.wrap(link)
        hint = soup.new_tag("div")
        hint["class"] = ["fullsize-hint"]
        hint_link = soup.new_tag("a", href=link["href"], target="_blank")
        hint_link["class"] = ["fullsize-link"]
        hint_link.string = "🔍 Open full-size image"
        hint.append(hint_link)
        link.insert_after(hint)

    ids = {t["id"] for t in soup.find_all(id=True)}
    for sec in soup.find_all(class_="extracted-section"):
        source_file = sec.get("data-source", "").split("#")[0]
        for a in sec.find_all("a", href=True):
            href = a["href"]
            if href.startswith("#") and len(href) > 1 and href[1:] not in ids and source_file:
                a["href"] = f"{source_file}{href}"

    # Self-link back to the supplement in embedded pages (e.g. "Back to Online Supplement")
    for a in soup.find_all("a", href="0_supplement.html"):
        parent = a.find_parent("p")
        (parent or a).decompose()

    return str(soup)


# Opens base64-embedded plots full size: links can't navigate to data: URIs,
# so decode the image into a blob and open its object URL (synchronously, so
# popup blockers allow it).
FULLSIZE_JS = """
<script>
document.addEventListener('click', function (e) {
  var a = e.target.closest('a.fullsize-link');
  if (!a || a.getAttribute('href') !== '#') return;
  e.preventDefault();
  var img = a.querySelector('img') ||
            (a.closest('.fullsize-hint') && a.closest('.fullsize-hint').previousElementSibling.querySelector('img'));
  if (!img) return;
  var parts = img.src.split(',');
  var mime = parts[0].match(/data:([^;]+)/)[1];
  var bin = atob(parts[1]);
  var arr = new Uint8Array(bin.length);
  for (var i = 0; i < bin.length; i++) arr[i] = bin.charCodeAt(i);
  window.open(URL.createObjectURL(new Blob([arr], {type: mime})), '_blank');
});
</script>
"""


# Floating TOC behaviour: collapse/expand button (state remembered per browser)
# and highlighting of the section currently being read.
TOC_JS = """
<script>
(function () {
  var toc = document.getElementById('toc');
  var btn = document.getElementById('toc-toggle');
  function setCollapsed(c) {
    toc.classList.toggle('collapsed', c);
    btn.innerHTML = c ? '&#9776;' : '&#8211;';
    btn.title = c ? 'Show contents' : 'Hide contents';
    btn.setAttribute('aria-expanded', String(!c));
    try { localStorage.setItem('supp-toc-collapsed', c ? '1' : '0'); } catch (e) {}
  }
  var saved = null;
  try { saved = localStorage.getItem('supp-toc-collapsed'); } catch (e) {}
  setCollapsed(saved === '1');
  btn.addEventListener('click', function () { setCollapsed(!toc.classList.contains('collapsed')); });

  // Scroll-spy: highlight the last TOC target whose top has scrolled past 1/4 of the viewport
  var links = Array.prototype.slice.call(toc.querySelectorAll('#toc-body a[href^="#"]'));
  var targets = links.map(function (a) { return document.getElementById(a.getAttribute('href').slice(1)); });
  var current = null, ticking = false;
  function update() {
    ticking = false;
    var line = window.innerHeight / 4, idx = 0;
    for (var i = 0; i < targets.length; i++) {
      if (targets[i] && targets[i].getBoundingClientRect().top <= line) idx = i;
    }
    var a = links[idx];
    if (a === current) return;
    if (current) current.classList.remove('active');
    a.classList.add('active');
    current = a;
    // keep the highlighted entry visible inside the TOC panel
    var body = document.getElementById('toc-body');
    var top = a.offsetTop - body.offsetTop;
    if (top < body.scrollTop || top > body.scrollTop + body.clientHeight - 30) {
      body.scrollTop = top - body.clientHeight / 3;
    }
  }
  window.addEventListener('scroll', function () {
    if (!ticking) { ticking = true; requestAnimationFrame(update); }
  }, { passive: true });
  update();
})();
</script>
"""


def get_head_assets(soup: BeautifulSoup) -> str:
    """Extract all <style>, <link>, and <script> tags from <head>."""
    head = soup.find("head")
    if not head:
        return ""
    parts = []
    for tag in head.children:
        if hasattr(tag, "name") and tag.name in ("style", "link", "script"):
            parts.append(str(tag))
    return "\n".join(parts)


def toc_item(anchor: str, label: str, depth: int) -> str:
    """One TOC entry; depth 0 = top-level heading (indented with padding, not &nbsp;)."""
    return (f'<li class="toc-d{min(depth, 3)}" style="padding-left:{depth * 1.1}em">'
            f'<a href="#{anchor}">{label}</a></li>')


def build_toc(structure: list) -> str:
    items = []
    current_level = 1
    for entry in structure:
        if entry[0] == "heading":
            _, text, level = entry
            anchor = re.sub(r"[^a-z0-9]+", "-", text.lower()).strip("-")
            items.append(toc_item(anchor, text, level - 1))
            current_level = level
        elif entry[0] == "section":
            _, filename, section_id = entry[:3]
            label = entry[3] if len(entry) > 3 else section_id.replace("-", " ").title()
            items.append(toc_item(section_id, label, current_level))
        elif entry[0] == "link":
            _, anchor, label = entry
            items.append(toc_item(anchor, label, current_level + 1))  # nested under the preceding section
        elif entry[0] == "image":
            _, filepath, caption, toc_label = entry
            anchor = re.sub(r"[^a-z0-9]+", "-", toc_label.lower()).strip("-")
            items.append(toc_item(anchor, toc_label, current_level))
    return "<ul>\n" + "\n".join(items) + "\n</ul>"


def main():
    cache = {}
    body_parts = []

    # Use the first HTML file's head for CSS/JS
    first_html = next(e[1] for e in STRUCTURE if e[0] == "section")
    head_soup = load_soup(first_html, cache)
    head_assets = get_head_assets(head_soup)

    toc_html = build_toc(STRUCTURE)
    current_level = None  # level of the most recent supplement heading

    for entry in STRUCTURE:
        kind = entry[0]

        if kind == "heading":
            _, text, level = entry
            anchor = re.sub(r"[^a-z0-9]+", "-", text.lower()).strip("-")
            body_parts.append(f'<h{level} id="{anchor}">{text}</h{level}>')
            current_level = level

        elif kind == "section":
            _, filename, section_id = entry[:3]
            try:
                soup = load_soup(filename, cache)
                html = extract_section(soup, section_id)
                # Nest the section's headings one level below the supplement heading above it
                if current_level is not None:
                    html = shift_headings(html, current_level + 1)
                # Source line: names the analysis script (.qmd) and links to the
                # section within the rendered HTML it was extracted from
                qmd_name = Path(filename).with_suffix(".qmd").name
                source_line = (
                    f'<div class="source-line">Source: <code>{qmd_name}</code> '
                    f'(<a href="{filename}#{section_id}">view in {filename}</a>)</div>'
                )
                body_parts.append(
                    f'<div class="extracted-section" data-source="{filename}#{section_id}">'
                    f'{source_line}{html}</div>'
                )
                print(f"  OK  {filename}#{section_id}")
            except FileNotFoundError as e:
                body_parts.append(f'<div class="missing-section"><em>{e}</em></div>')
                print(f"  MISSING  {e}")

        elif kind == "image":
            _, filepath, caption, toc_label = entry
            anchor = re.sub(r"[^a-z0-9]+", "-", toc_label.lower()).strip("-")
            img_path = BASE_DIR / filepath
            if img_path.exists():
                body_parts.append(
                    f'<div class="extracted-section" id="{anchor}">'
                    f'<figure><img src="{filepath}" alt="{caption}" style="max-width:100%;">'
                    f'<figcaption>{caption}</figcaption></figure></div>'
                )
                print(f"  OK  {filepath}")
            else:
                body_parts.append(f'<div class="missing-section"><em>Image not found: {filepath}</em></div>')
                print(f"  MISSING  {filepath}")

        elif kind == "note":
            _, html_text = entry
            body_parts.append(f'<div class="note-box">{html_text}</div>')

    combined_html = f"""<!DOCTYPE html>
<html>
<head>
  <meta charset="UTF-8">
  <title>Supplementary Materials — Selection Bias in TEDS</title>
  {head_assets}
  <style>
    body {{ max-width: 960px; margin: 0 auto; padding: 20px 40px; font-family: sans-serif; }}
    .extracted-section {{ border-left: 3px solid #dee2e6; padding-left: 16px; margin: 24px 0; }}
    .note-box {{ background: #fff3cd; border-left: 4px solid #ffc107; padding: 10px 15px; margin: 15px 0; border-radius: 0 5px 5px 0; }}
    .missing-section {{ color: red; font-style: italic; }}
    .source-line {{ font-size: 0.8em; color: #6c757d; margin-bottom: 6px; }}
    .source-line code {{ font-size: 0.95em; color: #6c757d; background: none; }}
    a.fullsize-link img {{ cursor: zoom-in; }}
    .fullsize-hint {{ font-size: 0.8em; margin: 2px 0 10px; }}
    /* Floating TOC: collapsible, highlights the section currently in view */
    #toc {{ position: fixed; top: 20px; right: 20px; width: 340px; max-height: 85vh; display: flex;
            flex-direction: column; background: #fff; border: 1px solid #dee2e6; border-radius: 8px;
            z-index: 100; font-size: 0.82em; box-shadow: 0 4px 14px rgba(0,0,0,0.10); line-height: 1.45; }}
    #toc-header {{ display: flex; justify-content: space-between; align-items: center;
                   padding: 8px 12px; border-bottom: 1px solid #dee2e6; font-weight: 600; color: #2c3e50; }}
    #toc-toggle {{ border: none; background: none; cursor: pointer; font-size: 1.1em; color: #6c757d;
                   padding: 0 4px; line-height: 1; }}
    #toc-toggle:hover {{ color: #2c3e50; }}
    #toc-body {{ overflow-y: auto; padding: 6px 6px 8px; }}
    #toc ul {{ list-style: none; padding-left: 0; margin: 0; }}
    #toc li a {{ display: block; color: #495057; text-decoration: none; padding: 2px 8px;
                 border-left: 3px solid transparent; border-radius: 0 4px 4px 0; }}
    #toc li a:hover {{ background: #f1f3f5; color: #2c3e50; }}
    #toc li.toc-d0 {{ margin-top: 6px; }}
    #toc li.toc-d0 a {{ font-weight: 600; color: #2c3e50; }}
    #toc li a.active {{ background: #e7f1fb; border-left-color: #3498db; color: #1a6fb0; font-weight: 600; }}
    #toc.collapsed {{ width: auto; }}
    #toc.collapsed #toc-body {{ display: none; }}
    #toc.collapsed #toc-header {{ border-bottom: none; gap: 8px; }}
    @media (max-width: 1280px) {{ #toc {{ display: none; }} }}
    #toc-inline {{ background: #f8f9fa; padding: 16px 20px; border-radius: 6px; margin: 20px 0;
                   font-size: 0.88em; line-height: 1.7; border-left: 4px solid #3498db; }}
    #toc-inline ul {{ list-style: none; padding-left: 0; margin: 0; }}
    #toc-inline a {{ color: #3498db; text-decoration: none; }}
    #toc-inline li.toc-d0 {{ font-weight: 600; margin-top: 4px; }}
    #toc-inline a:hover {{ text-decoration: underline; }}
    h1 {{ border-bottom: 2px solid #3498db; padding-bottom: 8px; }}
    h2, h3 {{ color: #2c3e50; }}
  </style>
</head>
<body>
  <h1 style="font-size:1.8em;">Supplementary Materials for TEDS Attrition Bias Paper</h1>
  <div id="toc-inline">
    <strong>Contents</strong>
    {toc_html}
  </div>
  <nav id="toc">
    <div id="toc-header">
      <span>Contents</span>
      <button id="toc-toggle" type="button" title="Hide contents" aria-expanded="true">&#8211;</button>
    </div>
    <div id="toc-body">{toc_html}</div>
  </nav>
  <hr>
  {postprocess("<hr>".join(body_parts))}
  {FULLSIZE_JS}
  {TOC_JS}
</body>
</html>"""

    out_path = BASE_DIR / "0_supplement.html"
    with open(out_path, "w", encoding="utf-8") as f:
        f.write(combined_html)
    print(f"\nWritten to: {out_path}")


if __name__ == "__main__":
    main()
