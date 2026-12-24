"""Builds the Climate Policy submission files from ../paper_CP.tex.
Run: python make_submission.py   (needs latexmk)
Follows the journal's Instructions for Authors: a manuscript with author details and an otherwise
identical anonymised one; abstract, then key policy insights, then keywords; statements before the
references; tables and figures on individual pages at the end; appendices as a separate
supplemental file; only cited works in the .bib. The parsing is that of ../submission_EE."""
import importlib.util, re, shutil, zipfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

HERE = Path(__file__).resolve().parent
PAPER = HERE.parent
BUILD = PAPER / "build" / "submission_CP"
spec = importlib.util.spec_from_file_location("ee", PAPER / "submission_EE" / "make_submission.py")
ee = importlib.util.module_from_spec(spec); spec.loader.exec_module(ee)
ee.BUILD = BUILD

INSIGHTS = [
    r"Differentiated carbon prices are not an alternative to international transfers: they are themselves equivalent to transfers, only implicit.",
    r"Any schedule of national carbon prices can be replaced by a uniform price with tradable emission rights that leaves every country at least as well off.",
    r"For three recent proposals with revenues kept at home, this would cut the coalition's emissions by 4--5\%, or raise every member's consumption by about 0.05\%.",
    r"No non-negative carbon price can give low emitters such as Nigeria as much as equal per capita emission rights would.",
    r"Negotiators can use our formula to convert price concessions into emission rights, and vice versa.",
]

AUTHORS = ee.AUTHORS.replace(r"\\[2pt]" + "\n" + r"\textsuperscript{*}",
    r"\\[2pt]" + "\nORCID: Adrien Fabre, \\href{https://orcid.org/0000-0001-5245-7772}{0000-0001-5245-7772}" + r"\\[2pt]" + "\n" + r"\textsuperscript{*}")
assert "ORCID" in AUTHORS

CONTRIBUTIONS = r"""\section*{Author contributions}
Adrien Fabre conceived and designed the study, and analysed and interpreted the results. Constance Gorge developed the software and produced the figures. Both authors drafted the paper. Adrien Fabre revised it critically for intellectual content. Both authors approved the final version to be published and agree to be accountable for all aspects of the work.

"""
ACKNOWLEDGEMENTS = r"""\section*{Acknowledgements}
We thank Marie Young-Brun and her co-authors for sharing the NICE model and for their advice.

"""
FUNDING = r"""\section*{Funding details}
This work was supported by the Agence Nationale de la Recherche under Grant ANR-24-CE03-7110. The funder had no role in the study.

"""
DISCLOSURE = r"""\section*{Disclosure statement}
The authors report there are no competing interests to declare.

"""

def cited(tex):
    return {k.strip() for m in re.findall(r"\\cite\w*\*?(?:\[[^\]]*\])*\{([^}]*)\}", tex) for k in m.split(",")}

def bibliography(keys):
    bib = (PAPER / "price_rights.bib").read_text(encoding="utf-8")
    out = []
    for k in sorted(keys):
        e = re.search(r"@(\w+)(\{%s,.*?\n\})" % re.escape(k), bib, re.S)
        assert e, k
        typ, body = e[1], e[2]
        body = re.sub(r"\n\s*(abstract|file|keywords|note|copyright|lccn) = \{[^\n]*\},?(?=\n)", "", body)
        out.append(f"@{typ}{body}")
    text = "\n\n".join(out) + "\n"
    assert "libgen" not in text.lower()
    return text

def split_source():
    """(preamble, main text, supplement, {path: flat name}) of the paper."""
    s, files = ee.manuscript_source("paper_CP.tex")
    pre, rest = s.split(r"\begin{document}")
    main, app = rest.split("\\clearpage\n\\appendix")
    # panels of Figure 1 moved to the appendix: Figure_A1a.pdf...
    moved = sorted(n for n in files.values() if re.match(r"Figure_1\w\.pdf", n) and n in app)
    for new, n in zip("abcdefgh", moved):
        app = app.replace(n, f"Figure_A1{new}.pdf")
        files = {k: f"Figure_A1{new}.pdf" if v == n else v for k, v in files.items()}
    return pre, main, app.replace(r"\end{document}", ""), files

def replace1(s, old, new):
    assert s.count(old) == 1, (s.count(old), old)
    return s.replace(old, new)

def main_text(main, anonymous):
    main = main[:main.index(r"\section*{Declaration of competing interest}")]
    a, b = main.index(r"\noindent\textbf{Keywords:}"), main.index(r"\noindent\textbf{JEL:}")
    insights = "\\noindent\\textbf{Key policy insights}\n\\begin{itemize}\n" + "".join(f"  \\item {i}\n" for i in INSIGHTS) + "\\end{itemize}\n\n"
    main = main[:a] + insights + main[a:b].rstrip() + "\n\n" + main[main.index(r"\clearpage", b):]
    link = r"\href{https://github.com/bixiou/NICE2020/tree/main/cap_and_share}{github.com/bixiou/NICE2020}."
    data = ("\\section*{Data availability statement}\nThe code (Julia, built on the Mimi implementation of NICE) and all inputs needed "
            "to reproduce the results are publicly available" + (". [Link removed for anonymous review.]" if anonymous else " at " + link) + "\n\n")
    ai = re.search(r"During the preparation of this work.*", MAIN_RAW)[0]
    back = DISCLOSURE + "\\section*{Declaration of generative AI use}\n" + ai + "\n\n" + data
    if not anonymous: back = CONTRIBUTIONS + ACKNOWLEDGEMENTS + FUNDING + back
    floats = []
    main = re.sub(r"\\begin\{(figure|table)\}.*?\\end\{\1\}\n?", lambda m: floats.append(m[0]) or "", main, flags=re.S)
    main = re.sub(r"\\FloatBarrier[^\n]*\n", "", main)
    floats = [re.sub(r"^(\\begin\{\w+\})\[[^\]]*\]", r"\1[p]", f) for f in sorted(floats, key=lambda f: f.startswith(r"\begin{figure}"))]
    assert len(floats) == 3
    return main + back + "\\singlespacing\n\\bibliographystyle{plainnat}\n\\bibliography{references}\n\n\\nolinenumbers\n" + \
        "".join("\\clearpage\n" + f for f in floats)

def labels(pre, main, app):
    """Numbers of all labels, from a compilation of the paper in one piece."""
    d = BUILD / "combined"; d.mkdir()
    for f in SRC_FILES: shutil.copy(f, d)
    (d / "combined.tex").write_bytes((pre + r"\begin{document}" + main + "\\clearpage\n\\appendix" + app + r"\end{document}").encode("utf-8"))
    ee.latexmk("combined.tex", d)
    return dict(re.findall(r"\\newlabel\{([^}@]+)\}\{\{([^{}]*)\}", (d / "combined.aux").read_text(encoding="utf-8", errors="replace")))

def hardcode(tex, own, numbers):
    """The two files are compiled separately: write out the references from one to the other."""
    def f(m):
        if m[2] in own: return m[0]
        return f"({numbers[m[2]]})" if m[1] == "eqref" else numbers[m[2]]
    return re.sub(r"\\(ref|eqref)\{([^}]*)\}", f, tex)

def own_labels(tex): return set(re.findall(r"\\label\{([^}]*)\}", tex))

def build(name, tex, bib):
    """Folder with the sources, compiled in a separate folder; PDF and zip copied here."""
    src = BUILD / name; src.mkdir()
    (src / f"{name}.tex").write_bytes(re.sub(r"\n{3,}", "\n\n", tex).encode("utf-8"))
    (src / "references.bib").write_bytes(bib.encode("utf-8"))
    for f in SRC_FILES:
        if f.name in tex: shutil.copy(f, src)
    work = BUILD / f"work_{name}"; shutil.copytree(src, work)
    ee.latexmk(f"{name}.tex", work)
    log = (work / f"{name}.log").read_text(encoding="utf-8", errors="replace")
    assert "undefined" not in log.lower().replace("undefined on input line 0", ""), f"undefined reference in {name}"
    shutil.copy(work / f"{name}.pdf", HERE); shutil.copy(work / f"{name}.bbl", src)
    with zipfile.ZipFile(HERE / f"{name}_latex.zip", "w", zipfile.ZIP_DEFLATED) as z:
        for f in sorted(src.iterdir()): z.write(f, f.name)

def cover_letter():
    d = BUILD / "cover_letter"; d.mkdir()
    shutil.copy(HERE / "source" / "cover_letter.tex", d)
    ee.latexmk("cover_letter.tex", d)
    shutil.copy(d / "cover_letter.pdf", HERE)

if __name__ == "__main__":
    if BUILD.exists(): shutil.rmtree(BUILD)
    BUILD.mkdir(parents=True)
    pre, main, app, files = split_source()
    MAIN_RAW = main
    shared = BUILD / "shared"; shared.mkdir()
    ee.font_map()
    for f, n in files.items():
        if f.suffix == ".tex": (shared / n).write_bytes(ee.strip_comments(f.read_text(encoding="utf-8")).encode("utf-8"))
    with ThreadPoolExecutor(4) as pool:
        list(pool.map(lambda x: ee.embed_fonts(x[0], shared / x[1]), [x for x in files.items() if x[0].suffix == ".pdf"]))
    shutil.copy(PAPER / "price_rights.bib", shared)
    SRC_FILES = sorted(shared.iterdir())
    numbers = labels(pre, main, app)
    # the supplement has no author names, so that one file serves both versions
    blind_pre = replace1(pre, AUTHORS_EE := ee.AUTHORS, "\\author{}\n\\date{}")
    blind_pre = re.sub(r"\\newcommand\{\\competinginterests\}[^\n]*\n", "", blind_pre)
    named_pre = replace1(re.sub(r"\\newcommand\{\\competinginterests\}[^\n]*\n", "", pre), AUTHORS_EE, AUTHORS)
    supp = replace1(app, r"\begin{center}\Large\bfseries Online Appendix\end{center}",
        "\\begin{center}\\Large\\bfseries Online Appendix\\\\[4pt]\\large International Transfers or Differentiated Carbon Prices?\\end{center}")
    supp = "\n\\appendix" + supp + "\n\\bibliographystyle{plainnat}\n\\bibliography{references}\n"
    doc = lambda p, body: hardcode(p + r"\begin{document}" + body + "\n\\end{document}\n", own_labels(body), numbers)
    named, blind = main_text(main, False), main_text(main, True)
    jobs = [("manuscript_with_author_details", doc(named_pre, named), named),
            ("manuscript_anonymised", doc(blind_pre, blind), blind),
            ("supplemental_online_appendix", doc(blind_pre, supp), supp + "".join(f.read_text(encoding="utf-8") for f in SRC_FILES if f.suffix == ".tex" and f.name in supp))]
    with ThreadPoolExecutor() as pool:
        # the anonymised files drop the URL of a preprint hosted on the author's GitHub account
        anon = lambda n, bib: bib if "author_details" in n else re.sub(r"\n\s*url = \{[^\n]*bixiou[^\n]*", "", bib)
        for j in [pool.submit(build, n, t, anon(n, bibliography(cited(c)))) for n, t, c in jobs] + [pool.submit(cover_letter)]: j.result()
