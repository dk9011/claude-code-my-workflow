"""Convert research_spec_exim_shutdown.md to a formatted Word document."""

import re
from docx import Document
from docx.shared import Pt, RGBColor, Inches
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

MD_PATH  = "quality_reports/research_spec_exim_shutdown.md"
OUT_PATH = "quality_reports/research_spec_exim_shutdown.docx"

doc = Document()

# --- Page margins ---
for section in doc.sections:
    section.top_margin    = Inches(1)
    section.bottom_margin = Inches(1)
    section.left_margin   = Inches(1.25)
    section.right_margin  = Inches(1.25)

# --- Styles ---
style_normal = doc.styles["Normal"]
style_normal.font.name = "Calibri"
style_normal.font.size = Pt(11)

def add_heading(doc, text, level):
    p = doc.add_heading(text, level=level)
    run = p.runs[0] if p.runs else p.add_run(text)
    run.font.color.rgb = RGBColor(0x01, 0x21, 0x69)  # primary_blue
    return p

def add_table_from_md(doc, header_row, data_rows):
    cols = len(header_row)
    table = doc.add_table(rows=1 + len(data_rows), cols=cols)
    table.style = "Table Grid"
    # Header
    hdr = table.rows[0].cells
    for i, h in enumerate(header_row):
        hdr[i].text = h.strip()
        for para in hdr[i].paragraphs:
            for run in para.runs:
                run.bold = True
    # Data rows
    for r_idx, row in enumerate(data_rows):
        cells = table.rows[r_idx + 1].cells
        for c_idx, cell in enumerate(row):
            cells[c_idx].text = cell.strip()
    doc.add_paragraph()  # spacing after table

def render_inline(para, text):
    """Add text to paragraph, rendering **bold** and `code` inline."""
    parts = re.split(r"(\*\*[^*]+\*\*|`[^`]+`)", text)
    for part in parts:
        if part.startswith("**") and part.endswith("**"):
            run = para.add_run(part[2:-2])
            run.bold = True
        elif part.startswith("`") and part.endswith("`"):
            run = para.add_run(part[1:-1])
            run.font.name = "Courier New"
            run.font.size = Pt(10)
        else:
            para.add_run(part)

# --- Parse and render markdown ---
with open(MD_PATH, encoding="utf-8") as f:
    lines = f.readlines()

i = 0
in_code_block = False
code_lines = []
table_lines = []

while i < len(lines):
    line = lines[i].rstrip("\n")

    # Code block
    if line.strip().startswith("```"):
        if not in_code_block:
            in_code_block = True
            code_lines = []
        else:
            in_code_block = False
            para = doc.add_paragraph()
            run = para.add_run("\n".join(code_lines))
            run.font.name = "Courier New"
            run.font.size = Pt(9)
            para.paragraph_format.left_indent = Inches(0.3)
        i += 1
        continue

    if in_code_block:
        code_lines.append(line)
        i += 1
        continue

    # Markdown table: collect consecutive | lines
    if line.strip().startswith("|"):
        table_lines = [line]
        i += 1
        while i < len(lines) and lines[i].strip().startswith("|"):
            table_lines.append(lines[i].rstrip("\n"))
            i += 1
        # Parse table: skip separator row (---|---)
        rows = []
        for tl in table_lines:
            cells = [c for c in tl.strip().strip("|").split("|")]
            if all(re.match(r"^[-: ]+$", c.strip()) for c in cells):
                continue  # separator row
            rows.append(cells)
        if rows:
            add_table_from_md(doc, rows[0], rows[1:])
        continue

    # Headings
    if line.startswith("# ") and not line.startswith("## "):
        add_heading(doc, line[2:].strip(), level=1)
    elif line.startswith("## "):
        add_heading(doc, line[3:].strip(), level=2)
    elif line.startswith("### "):
        add_heading(doc, line[4:].strip(), level=3)
    elif line.startswith("#### "):
        add_heading(doc, line[5:].strip(), level=4)

    # Horizontal rule
    elif line.strip() in ("---", "***", "___"):
        doc.add_paragraph()  # just spacing

    # Metadata lines (**Key:** value)
    elif line.startswith("**") and ":**" in line:
        para = doc.add_paragraph()
        render_inline(para, line)

    # Bullet points
    elif line.startswith("- "):
        para = doc.add_paragraph(style="List Bullet")
        render_inline(para, line[2:])

    # Numbered list
    elif re.match(r"^\d+\. ", line):
        para = doc.add_paragraph(style="List Number")
        render_inline(para, re.sub(r"^\d+\. ", "", line))

    # Empty line
    elif line.strip() == "":
        pass  # skip; headings/paragraphs handle their own spacing

    # Normal paragraph
    else:
        para = doc.add_paragraph()
        render_inline(para, line)

    i += 1

doc.save(OUT_PATH)
print(f"Saved: {OUT_PATH}")
