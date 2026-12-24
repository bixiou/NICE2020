"""Builds the Ecological Economics submission files from ../paper.tex.
Run: python make_submission.py   (needs latexmk and python-docx)
Follows the journal's Guide for Authors (single-anonymised review, so authors are named):
the manuscript source is stripped of comments and flattened (no subfolders), with the
acknowledgements, funding and CRediT sections before the references."""
import re, shutil, subprocess, zipfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

HERE = Path(__file__).resolve().parent
PAPER = HERE.parent
BUILD = PAPER / "build" / "submission_EE"
SRC = BUILD / "manuscript_latex"

# CRediT roles (required by the journal)
CREDIT = r"""\textbf{Adrien Fabre}: Conceptualization, Data curation, Formal analysis, Funding acquisition, Investigation, Methodology, Project administration, Resources, Supervision, Validation, Writing -- original draft, Writing -- review and editing. \textbf{Constance Gorge}: Software, Visualization, Writing -- original draft."""

AUTHORS = r"""\author{Adrien Fabre\textsuperscript{a,b,*} \and Constance Gorge\textsuperscript{b}}
\date{\normalsize
\textsuperscript{a}Centre National de la Recherche Scientifique (CNRS), 3 rue Michel-Ange, 75016 Paris, France\\[2pt]
\textsuperscript{b}Centre International de Recherche sur l'Environnement et le D\'eveloppement (CIRED), 45 bis avenue de la Belle Gabrielle, 94736 Nogent-sur-Marne, France\\[2pt]
\textsuperscript{*}Corresponding author: \href{mailto:adrien.fabre@cnrs.fr}{adrien.fabre@cnrs.fr}}"""

BACK_MATTER = r"""\section*{Acknowledgements}
We thank Marie Young-Brun and her co-authors for sharing the NICE model and for their advice.

\section*{Funding}
This work was supported by the Agence Nationale de la Recherche [grant number ANR-24-CE03-7110]. The funding source had no role in the study.

"""

HIGHLIGHTS = [
    "Differentiated carbon prices are equivalent to transfers under a uniform price",
    "To first order, equivalent rights equal national emissions under differentiation",
    "With equivalent rights, a uniform price cuts coalition emissions by 4–5%",
    "Differentiation loses about $0.5 of consumption per dollar of implicit transfer",
    "Non-negative prices cannot replicate equal per capita rights for low emitters",
]

def strip_comments(tex):
    out = []
    for line in tex.split("\n"):
        m = re.match(r"((?:[^\\%]|\\.)*)%", line)
        if m:
            if not m.group(1).strip():
                continue                      # comment-only line
            line = m.group(1) + "%"           # keep the % (it swallows the newline)
        out.append(line)
    return "\n".join(out)

def braces(s, i):
    """Content of the group opening at s[i], and the index after it."""
    assert s[i] == "{", s[i:i + 40]
    depth, j = 0, i
    while True:
        if s[j] == "\\": j += 2; continue
        depth += (s[j] == "{") - (s[j] == "}")
        j += 1
        if depth == 0: return s[i + 1:j - 1], j

def inline_iffileexists(s):
    while (i := s.find(r"\IfFileExists")) >= 0:
        path, j = braces(s, i + len(r"\IfFileExists"))
        yes, j = braces(s, j)
        _, j = braces(s, j)
        assert (PAPER / path).exists(), path
        s = s[:i] + re.sub(r"^%\n", "", yes) + s[j:]
    return s

def manuscript_source(name="paper.tex"):
    s = strip_comments((PAPER / name).read_text(encoding="utf-8"))
    a, b = s.index(r"\providecommand*{\version}"), s.index(r"\usepackage[utf8]{inputenc}")
    s = s[:a] + s[b:]                                              # version switch
    s = re.sub(r"\\iftitlepage\b.*?\\fi\b\n?", "", s, flags=re.S)
    s = re.sub(r"\\ifblind\b(.*?)(?:\\else\b.*?)?\\fi\b\n?",      # no blank line (paragraph break) left
               lambda m: re.sub(r"^\s*\n", "", m.group(1)), s, flags=re.S)
    geo = r"\usepackage[margin=1.3in]{geometry}"      # taller page: the full-page floats overran the page number
    assert geo in s
    s = s.replace(geo, r"\usepackage[hmargin=1.3in,vmargin=0.75in]{geometry}")
    s = inline_iffileexists(s)
    def sub(old, new):
        nonlocal s
        assert s.count(old) == 1, (s.count(old), old)
        s = s.replace(old, new)
    # single-anonymised review: put the author details back
    s, n = re.subn(r"[ \t]*\\author\{\}\s*\\date\{\}", lambda m: AUTHORS, s); assert n == 1
    sub("[anonymised for review]", r"\href{https://github.com/bixiou/NICE2020/tree/main/cap_and_share}{github.com/bixiou/NICE2020}.")
    sub(r"\section*{Declaration of generative AI use}", r"\section*{Declaration of generative AI and AI-assisted technologies in the manuscript preparation process}")
    credit = "\\section*{CRediT authorship contribution statement}\n" + CREDIT + "\n\n" if CREDIT else ""
    sub("\\singlespacing\n\\bibliographystyle", credit + BACK_MATTER + "\\singlespacing\n\\bibliographystyle") if "\\singlespacing\n\\bibliographystyle" in s else \
        sub("\\singlespacing\n  \\bibliographystyle", credit + BACK_MATTER + "\\singlespacing\n  \\bibliographystyle")
    # Table A.1, Fig. B.1: numbered by appendix
    for f, letter in (("table", "Table"), ("figure", "Figure")):
        sub(r"\renewcommand{\the%s}{A\arabic{%s}}" % (f, f),
            r"\counterwithin{%s}{section}" % f)
    assert not re.search(r"\\(ifblind|iftitlepage|else|fi|IfFileExists)\b", s)
    files = {}
    def flat(m):
        p = PAPER / m.group(2)
        name = p.name
        if p.suffix == ".pdf":                    # Figure_1a.pdf ... Figure_B1h.pdf, in order of appearance
            fig = "B1" if "eqpc" in name else "1"
            name = f"Figure_{fig}{'abcdefgh'[sum(n.startswith(f'Figure_{fig}') for n in files.values())]}.pdf"
        files[p] = name
        return m.group(1) + "{" + name + "}"
    s = re.sub(r"(\\input|\\includegraphics(?:\[[^\]]*\])?)\{([^}]*)\}", flat, s)
    assert len(set(files.values())) == len(files), "name clash"
    return re.sub(r"\n{3,}", "\n\n", s), files

def run(*cmd):
    return subprocess.run(cmd, check=True, capture_output=True, text=True, encoding="utf-8", errors="replace").stdout

def font_map():
    """TeX Live's Ghostscript ships without a font map: point it to TeX Live's own URW fonts."""
    d = BUILD / "fontmap"; d.mkdir()
    fonts = {"Helvetica": "uhvr8a.pfb", "Helvetica-Bold": "uhvb8a.pfb", "Symbol": "usyr.pfb"}
    (d / "Fontmap.GS").write_text("".join(f"/{n} ({run('kpsewhich', f).strip()}) ;\n" for n, f in fonts.items()))

def embed_fonts(src, dst):
    """R does not embed Helvetica and Symbol; the journal requires embedded fonts."""
    out = run("rungs", "-dBATCH", "-dNOPAUSE", "-dNOSAFER", f"-I{BUILD / 'fontmap'}", "-sDEVICE=pdfwrite",
              "-dEmbedAllFonts=true", "-dAutoRotatePages=/None", "-o", str(dst), "-c",
              "<< /NeverEmbed [ ] >> setdistillerparams", "-f", str(src))
    # Ghostscript exits with 0 even when it drops the text: check
    chars = lambda f: sorted("".join(run("pdftotext", str(f), "-").split()))
    fonts = run("pdffonts", str(dst)).splitlines()[2:]
    if "error" in out.lower() or chars(src) != chars(dst) or not fonts or any(l.split()[-5] != "yes" for l in fonts):
        raise SystemExit(f"font embedding failed for {src.name}:\n{out}\n" + "\n".join(fonts))

def latexmk(tex, cwd):
    r = subprocess.run(["latexmk", "-pdf", "-interaction=nonstopmode", tex], cwd=cwd,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    if r.returncode: raise SystemExit(f"latexmk failed: see the log of {tex} in {cwd}")

def manuscript():
    text, files = manuscript_source()
    SRC.mkdir(parents=True)
    (SRC / "manuscript.tex").write_bytes(text.encode("utf-8"))
    for f, name in files.items():
        if f.suffix == ".tex":
            (SRC / name).write_bytes(strip_comments(f.read_text(encoding="utf-8")).encode("utf-8"))
    font_map()
    with ThreadPoolExecutor(4) as pool:
        list(pool.map(lambda x: embed_fonts(x[0], SRC / x[1]), [x for x in files.items() if x[0].suffix == ".pdf"]))
    shutil.copy(PAPER / "price_rights.bib", SRC)
    sources = sorted(SRC.iterdir())
    work = BUILD / "work"; shutil.copytree(SRC, work)
    latexmk("manuscript.tex", work)
    shutil.copy(work / "manuscript.pdf", HERE)
    shutil.copy(work / "manuscript.bbl", SRC)
    with zipfile.ZipFile(HERE / "manuscript_latex.zip", "w", zipfile.ZIP_DEFLATED) as z:
        for f in sources + [SRC / "manuscript.bbl"]: z.write(f, f.name)

def highlights():
    import docx
    d = docx.Document(); d.core_properties.author = ""
    d.add_heading("Highlights", 1)
    for h in HIGHLIGHTS:
        assert len(h) <= 85, (len(h), h)
        d.add_paragraph(h, style="List Bullet")
    d.save(HERE / "highlights.docx")

def title_page_docx():
    """Same content as source/title_page.tex: the submission site refuses a PDF title page."""
    import docx
    from docx.shared import Pt
    d = docx.Document(); d.core_properties.author = ""
    d.styles["Normal"].font.name = "Times New Roman"; d.styles["Normal"].font.size = Pt(12)
    def par(*runs, size=12):                      # runs: text, or (text,) for superscript
        p = d.add_paragraph(); p.alignment = 1
        for r in runs:
            x = p.add_run(r if isinstance(r, str) else r[0]); x.font.size = Pt(size)
            x.font.superscript = not isinstance(r, str)
    par("International Transfers or Differentiated Carbon Prices?", size=18)
    par("Adrien Fabre", ("a,b,*",), "    Constance Gorge", ("b",), size=14)
    par(("a",), "Centre National de la Recherche Scientifique (CNRS), 3 rue Michel-Ange, 75016 Paris, France")
    par(("b",), "Centre International de Recherche sur l'Environnement et le Développement (CIRED), "
        "45 bis avenue de la Belle Gabrielle, 94736 Nogent-sur-Marne, France")
    par(("*",), "Corresponding author: adrien.fabre@cnrs.fr")
    for head, text in re.findall(r"\\section\*\{(.+?)\}\n(.+)", BACK_MATTER):
        par(""); d.add_paragraph().add_run(head).bold = True; d.add_paragraph(text)
    d.save(HERE / "title_page.docx")

def front_matter(name):
    d = BUILD / name; d.mkdir()
    shutil.copy(HERE / "source" / f"{name}.tex", d)
    latexmk(f"{name}.tex", d)
    shutil.copy(d / f"{name}.pdf", HERE)

if __name__ == "__main__":
    if BUILD.exists(): shutil.rmtree(BUILD)
    BUILD.mkdir(parents=True)
    highlights()
    title_page_docx()
    with ThreadPoolExecutor() as pool:            # independent compilations, in separate folders
        jobs = [pool.submit(manuscript)] + [pool.submit(front_matter, n) for n in ("title_page", "cover_letter")]
        for j in jobs: j.result()
    shutil.copy(PAPER / "deprecated" / "declarationStatement.docx", HERE / "declaration_competing_interests.docx")
