"""Patch custom-callout's stylesheet to name its icon font's real folder."""


def fix_font_path(target):
    """Point custom-callout's stylesheet at the web font's real location.

    Upstream's `assets/css/fontawesome.css` names `fa-solid-900.woff2` next to
    itself, but the font is in `assets/webfonts/`. Quarto 1.10.19 copies both
    into one folder, so there the icons load with or without this patch; no
    older version was tested (Morrison-Lab/qwt#311).
    The copy this repository used to vendor carried this one-line fix.
    """
    css = target / "assets" / "css" / "fontawesome.css"
    text = css.read_text()
    broken = "url('fa-solid-900.woff2')"
    fixed = "url('../webfonts/fa-solid-900.woff2')"
    if broken not in text:
        raise SystemExit(f"install-extensions: {css} no longer has {broken}")
    css.write_text(text.replace(broken, fixed))
