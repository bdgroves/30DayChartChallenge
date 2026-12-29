"""Shared bits for the 2027 sketches: the house frame without a day number (there's no days.yml yet)."""
import sys
from pathlib import Path
HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "toolkit"))
import dcc  # noqa: E402


def frame(fig, prompt, title, subtitle, source, note=""):
    k = len(fig.texts)                           # charts may have their own text already
    dcc.day_info = lambda day: {"theme": prompt, "title": title}
    dcc.frame(fig, 0, subtitle=subtitle, source=source, note=note)
    fig.texts[k].set_text(f"TUOLUMNE COUNTY SKETCH  ·  2026 PROMPT: {prompt.upper()}")
    for t in fig.texts:
        t.set_wrap(False)
    w, h = fig.get_size_inches()                 # the frame's header offsets are for a square
    if h > w:
        fig.texts[k + 1].set_y(0.947); fig.texts[k + 2].set_y(0.896)


def save(fig, file, alt):
    out = Path(file).resolve().parent / "out"; out.mkdir(exist_ok=True)
    fig.savefig(out / "chart.png", dpi=dcc.DPI, facecolor=fig.get_facecolor())
    (out / "alt.txt").write_text(alt.strip() + "\n", encoding="utf-8")
    print("saved", out.parent.name)
