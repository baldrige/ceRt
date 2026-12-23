"""State (and territorial, D.C. and military) courts for decision_below.py: the
CourtListener ids a court's decisions are filed under, and the ways its docket
numbers may be written there. See docs/decision-below.md.

Names are as the Supreme Court's docket writes them. A court not listed here is
not looked up: trial courts are left out on purpose.
"""
import re

HIGH = {   # "Supreme Court of <state>"; any ", <district>" is dropped
    'Alabama': 'ala', 'Alaska': 'alaska', 'Arizona': 'ariz', 'Arkansas': 'ark', 'California': 'cal',
    'Colorado': 'colo', 'Connecticut': 'conn', 'Delaware': 'del', 'Florida': 'fla', 'Georgia': 'ga',
    'Guam': 'guam', 'Hawaii': 'haw', 'Idaho': 'idaho', 'Illinois': 'ill', 'Indiana': 'ind', 'Iowa': 'iowa',
    'Kansas': 'kan', 'Kentucky': 'ky', 'Louisiana': 'la', 'Maine': 'me', 'Maryland': 'md', 'Michigan': 'mich',
    'Minnesota': 'minn', 'Mississippi': 'miss', 'Missouri': 'mo', 'Montana': 'mont', 'Nebraska': 'neb',
    'Nevada': 'nev', 'New Hampshire': 'nh', 'New Jersey': 'nj', 'New Mexico': 'nm', 'North Carolina': 'nc',
    'North Dakota': 'nd', 'Ohio': 'ohio', 'Oklahoma': 'okla', 'Oregon': 'or', 'Pennsylvania': 'pa',
    'Puerto Rico': 'prsupreme', 'Rhode Island': 'ri', 'South Carolina': 'sc', 'South Dakota': 'sd',
    'Tennessee': 'tenn', 'Texas': 'tex', 'the Virgin Islands': 'virginislands', 'Utah': 'utah',
    'Vermont': 'vt', 'Virginia': 'va', 'Washington': 'wash', 'Wisconsin': 'wis', 'Wyoming': 'wyo'}
APPEALS = {   # "Court of Appeals of <state>", and its variants below
    'Alaska': 'alaskactapp', 'Arizona': 'arizctapp', 'Arkansas': 'arkctapp', 'California': 'calctapp',
    'Colorado': 'coloctapp', 'Connecticut': 'connappct', 'Florida': 'fladistctapp', 'Georgia': 'gactapp',
    'Hawaii': 'hawapp', 'Idaho': 'idahoctapp', 'Illinois': 'illappct', 'Indiana': 'indctapp',
    'Iowa': 'iowactapp', 'Kansas': 'kanctapp', 'Kentucky': 'kyctapp', 'Louisiana': 'lactapp',
    'Maryland': 'mdctspecapp', 'Massachusetts': 'massappct', 'Michigan': 'michctapp',
    'Minnesota': 'minnctapp', 'Mississippi': 'missctapp', 'Missouri': 'moctapp', 'Nebraska': 'nebctapp',
    'Nevada': 'nevapp', 'New Mexico': 'nmctapp', 'New York': 'ny', 'North Carolina': 'ncctapp',
    'Ohio': 'ohioctapp', 'Oregon': 'orctapp', 'South Carolina': 'scctapp', 'Tennessee': 'tennctapp',
    'Texas': 'texapp', 'Utah': 'utahctapp', 'Virginia': 'vactapp', 'Washington': 'washctapp',
    'West Virginia': 'wvactapp', 'Wisconsin': 'wisctapp'}
OTHER = [
    (r'United States Court of Appeals for the Armed Forces', 'armfor'),
    (r'District of Columbia Court of Appeals', 'dc'),
    (r'Supreme Court of Appeals of West Virginia', 'wva'),
    (r'Supreme Judicial Court of Massachusetts', 'mass'),
    (r'Supreme Judicial Court of Maine', 'me'),
    (r'(?:Appellate Division, )?Supreme Court of New York(?:, Appellate Division)?, \w+ (?:Judicial )?Department', 'nyappdiv'),
    (r'Superior Court of New Jersey, Appellate Division', 'njsuperctappdiv'),
    (r'Superior Court of Pennsylvania', 'pasuperct'),
    (r'Commonwealth Court of Pennsylvania', 'pacommwct'),
    (r'Court of Criminal Appeals of Alabama', 'alacrimapp'),
    (r'Court of Civil Appeals of Alabama', 'alacivapp'),
    (r'Court of Criminal Appeals of Oklahoma', 'oklacrimapp'),
    (r'Court of Civil Appeals of Oklahoma', 'oklacivapp'),
    (r'Court of Criminal Appeals of Tennessee', 'tenncrimapp'),
    (r'Court of Criminal Appeals of Texas', 'texcrimapp'),
]
ORDINALS = ['First', 'Second', 'Third', 'Fourth', 'Fifth', 'Sixth', 'Seventh', 'Eighth', 'Ninth', 'Tenth',
            'Eleventh', 'Twelfth', 'Thirteenth', 'Fourteenth', 'Fifteenth']


def court_ids(name):
    """The CourtListener ids to try for a court, most likely first; [] if not covered."""
    name = name.strip()
    for rx, cid in OTHER:
        if re.match(rx + r'(?:,|$)', name):
            return [cid]
    m = re.match(r'Supreme Court of ([^,]+)(?:,|$)', name)
    # New York's "Supreme Court" is a trial court unless OTHER matched a Department.
    if m and m[1] in HIGH:
        return [HIGH[m[1]]]
    m = re.match(r'(?:Intermediate |District )?(?:Court of Appeals?|Court of Appeals|Appellate Court|Appeals Court) '
                 r'of ([^,]+)(?:, (.*))?$', name)
    if not m or m[1] not in APPEALS:
        return []
    if m[1] == 'California' and m[2]:   # filed by district, the Fourth by division
        d, _, div = m[2].partition(' Appellate District')
        if d not in ORDINALS[:6]:
            return []
        if d != 'Fourth':
            return [f'calctapp{ORDINALS.index(d) + 1}d']
        div = div.replace(', Division ', '')
        return [f"calctapp4d{['One', 'Two', 'Three'].index(div) + 1}"] if div in ('One', 'Two', 'Three') else []
    ids = [APPEALS[m[1]]]
    if m[1] == 'Texas' and m[2]:   # newer decisions are filed by district
        d = m[2].split(' ')[0]
        if d in ORDINALS:
            ids.insert(0, f'txctapp{ORDINALS.index(d) + 1}')
    return ids


TERM_RX = re.compile(r'(\d+)(?:, September Term,? |-)(\d{4})(?:-Term)?')


def split_numbers(name, text):
    """The docket numbers in "24A-CT-497" or "A24A1700, A24A1701". Maryland's
    ("2, September Term, 2023") and Delaware's ("331, 2025") hold a comma."""
    if name.endswith('of Maryland') and TERM_RX.search(text):
        return [m[0] for m in TERM_RX.finditer(text)]
    if name.endswith('of Delaware'):
        return re.findall(r'\d+, \d{4}', text)
    # A comma inside a number (Kansas's 127,283) has no space after it.
    return list(dict.fromkeys(n for n in re.split(r'[,;]\s+|\s+(?:and|&)\s+', text.strip()) if re.search(r'\d', n)))


def number_forms(cid, num):
    """How CourtListener may write a docket number, the Supreme Court's form first."""
    out = [num]
    if cid in ('md', 'mdctspecapp'):
        m = TERM_RX.match(num)
        if m:
            n, yy = m[1], m[2][2:]
            return list(dict.fromkeys([f'{n}/{yy}', f"{n.lstrip('0')}/{yy}", f'{n.zfill(4)}/{yy}']))
    if re.search(r'\d,\d{3}', num):
        out.append(re.sub(r'(?<=\d),(?=\d{3})', '', num))
    # The year: 2024SA272 / 24SA272, 2023-P-1503 / 23-P-1503, 3D2023-880 / 3D23-0880.
    m = re.match(r'^(\dD)?(20)?(\d\d)(?=[A-Z-])(.*)$', num)
    if m and (m[2] or cid in ('colo', 'coloctapp', 'mass', 'massappct', 'fladistctapp', 'iowa', 'iowactapp', 'ky', 'kyctapp')):
        pre, rest = m[1] or '', m[4]
        if pre and re.fullmatch(r'-\d+', rest):
            rest = '-' + rest[1:].zfill(4)
        out.append(pre + ('20' if pre else '') + m[3] + rest)   # Florida's take the long year, others the short
    m = re.match(r'^(.+?\d)-(?:MR|CR|FC|PR|CA|SCT|COA|I{1,3}|C\.A\.)$', num)   # a trailing division or case type
    if m:
        out.append(m[1])
    if re.search(r'\bC\.?D\.? \d{4}$', num):
        out += [re.sub(r'C\.?D\.?', x, num) for x in ('C.D.', 'CD')]
    return list(dict.fromkeys(out))


HIGH_IDS = {*HIGH.values(), 'ny', 'wva', 'mass', 'texcrimapp', 'oklacrimapp', 'dc', 'armfor'}


def denies_review(cid, text):
    """Is this only a high court's order declining to hear the case? The decision a
    reader wants is then an intermediate court's, under a number we do not have,
    so the page gets no link. A bare "Affirmed." is a decision and keeps its link."""
    text = ' '.join((text or '').split())
    if cid not in HIGH_IDS or not text or len(text) > 1500:
        return False
    return bool(re.search(r'\b(?:writ|review|appeal|application|petition|certiorari|certification|mandamus)\b[^.;]{0,60}\bdenied\b'
                          r'|\bden(?:y|ies|ying)\b[^.;]{0,60}\b(?:review|leave|application|petition|certiorari|writ)\b',
                          text[:400], re.I))


def _tokens(s):
    s = re.sub(r'(?<=\d),(?=\d{3}(?!\d))', '', s.upper())
    return [t.lstrip('0') or '0' for t in re.findall(r'[A-Z]+|\d+', s)]


def same_number(cid, ours, theirs, named):
    """Is the docket number CourtListener gives this decision ours, punctuation,
    leading zeros and wrapping text aside? ("102,940-3", "WD 86638", "Index No.
    654819/18 ... Case No. 2023-04872, 2023-04874".) A short number, which could
    turn up by chance, counts only if the parties match too (`named`)."""
    theirs = theirs or ''
    if cid == 'md':   # 23agpc/23, 45pc/25
        theirs = re.sub(r'(?<=\d)[a-z]+(?=/)', '', theirs)
    b = _tokens(theirs)
    flat = {re.sub(r'[^A-Z0-9]', '', w.upper()) for w in theirs.split()}   # Minnesota's a250195
    for form in number_forms(cid, ours):
        a = _tokens(form)
        if not named and len(re.sub(r'[^A-Za-z0-9]', '', form).lstrip('0')) < 6:
            continue
        if any(b[i:i + len(a)] == a for i in range(len(b) - len(a) + 1)):
            return True
        if len(a) > 1 and re.sub(r'[^A-Z0-9]', '', form.upper()) in flat:
            return True
    return False


_COMMON = set('the and inc llc llp ltd corp company state people commonwealth united states city county board '
              'department matter estate appeal interest parte rel aka dba for its his her others court'.split())


def name_words(s):
    return {w for w in re.findall(r'[a-z]{3,}', (s or '').lower())} - _COMMON
