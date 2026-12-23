"""What decision_below.py says about a decision besides its address: published or
not, who wrote it, and any dissent. See docs/decision-below.md, "What the line says".

Every reading here errs towards saying nothing. In particular nothing ever says
"no dissent": CourtListener has not split every decision into separate opinions.
"""
import datetime as dt
import re

FULL_NAMES = {   # surnames CourtListener cuts short or miscapitalises, by court
    ('ca7', 'Eve'): 'St. Eve', ('ca7', 'St.Eve'): 'St. Eve', ('ca9', 'Alba'): 'de Alba',
    ('ca9', 'Vandyke'): 'VanDyke', ('wash', 'McCloud'): 'Gordon McCloud'}
NAME_RX = re.compile(r"[^\W\d_][\w'’\-]*(?: [^\W\d_][\w'’\-]*)?")


def judge(court, s):
    """One judge's surname, or '' for a list, a fragment or anything else."""
    s = ' '.join((s or '').split())
    if court in ('pa', 'pasuperct', 'pacommwct') and re.fullmatch(r"[^,]+, [A-Z][a-z]+(?: [A-Z]\.)?", s):
        s = s.split(',')[0]   # "Dougherty, Kevin M."
    if (court, s) in FULL_NAMES:
        return FULL_NAMES[(court, s)]
    if not NAME_RX.fullmatch(s) or not s[0].isupper() or re.search(r'whom|join|dissent|concur|curiam|judge|justice|court', s, re.I):
        return ''
    return s


def dissent_kind(kind, text):
    """'full', 'part' or None, from an opinion's type and how it opens. The "in
    part" type also covers a judge who concurs in part and does not dissent, and
    a dissent from the denial of rehearing is not one from this decision."""
    start = ' '.join((text or '').split())[:600]
    if re.search(r'dissent\w*,? from the (?:denial|order denying)', start, re.I):
        return None
    if re.search(r'dissent\w*\s+in\s+part', start, re.I):
        return 'part'
    if kind == '040dissent':
        return 'full'
    return 'part' if re.search(r'\bdissent', start, re.I) else None


# A separate opinion's own heading. "KING, Circuit Judge, dissenting:" is one;
# a citation, "(Ambro, J., dissenting)", is mixed case, abbreviated and in brackets.
_JOIN = r"(?:,? (?:with whom|joined by) [^:()]{3,250}?,)?"
HEADING_RX = re.compile(
    r"(?<![(\w])(?:[\w.'’\-]+, (?:(?:Senior|Chief) (?:Circuit |District )?|Circuit |District )Judge|[A-Z][A-Z.'’\- ]*[A-Z], (?:C\. ?)?J\.)"
    + _JOIN + r",? \(?(?:concurring in part and |concurring in the judgment in part and )?dissenting( in part)?\)?\s*[:.]", re.I)


def headed_dissents(text):
    """[in part?, ...] for each dissent's heading in a whole decision's text."""
    out = {}
    for m in HEADING_RX.finditer(' '.join((text or '').split())):
        who = m[0].split(',')[0].split()[-1]
        if re.search(r', (?:C\. ?)?J\.', m[0]) and who != who.upper():
            continue
        out[who.upper()] = int(bool(m[1]))
    return list(out.values())


def details(client, court, federal, cluster_id):
    """{'s': status, 'by': author, 'dis': [[name, in part?], ...]}, empties left out."""
    out = {}
    if federal:   # state courts' labels are unreliable: a bare "Affirmed." is "Published"
        s = client.status(cluster_id)
        if s in ('Published', 'Unpublished'):
            out['s'] = s.lower()
    ops = client.opinions(cluster_id)
    lead = [o for o in ops if o.get('type') == '020lead']
    if len(lead) == 1:
        by = lead[0].get('author_str') or ''
        by = 'per curiam' if lead[0].get('per_curiam') or by.strip().lower() == 'per curiam' else judge(court, by)
        if by:
            out['by'] = by
    dis = []
    for o in ops:
        if o.get('type') in ('040dissent', '035concurrenceinpart'):
            k = dissent_kind(o['type'], client.opinion_text(o['id']))
            if k:
                dis.append([judge(court, o.get('author_str')), int(k == 'part')])
    if not dis and out.get('s') == 'published':
        # The split can leave a dissent out, even where it names the author.
        whole = [o for o in ops if o.get('type') == '010combined'] or lead
        if whole:
            dis = [['', part] for part in headed_dissents(client.opinion_text(whole[0]['id']))]
    if dis:
        out['dis'] = dis
    return out


def due(entry, today, waits):
    """Read a match once, then again on the retry schedule while CourtListener may
    still split it into opinions. An unpublished one rarely names its author."""
    if not entry.get('id'):
        return False
    if 'about' not in entry:
        return True
    a, n = entry['about'], entry.get('looks', 1)
    if a.get('by') or a.get('s') == 'unpublished' or n > len(waits):
        return False
    return today >= dt.date.fromisoformat(entry['looked']) + dt.timedelta(days=waits[n - 1])
