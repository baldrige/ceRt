"""Schema for per-Justice oral argument questioning stance classification (Jev).

The docstrings are the rubric Jev scores from (zero-shot, calibrated token
probabilities over the five classes). Changing any wording changes DEFS below
so arguments/lean_scores.json knows to re-score under the new rubric.
"""
import hashlib
from enum import Enum
from pathlib import Path

from pydantic import BaseModel, Field
from pydantic_ai import UseEnumMemberDocstrings

DEFS = hashlib.sha256(
    Path(__file__).read_bytes().replace(b"\r\n", b"\n")
).hexdigest()[:12]


class HarderOn(UseEnumMemberDocstrings, str, Enum):
    much_harder_on_pet = "much_harder_on_pet"
    """The Justice is markedly more skeptical, critical, or hostile toward petitioner's counsel
    than toward respondent's counsel: pressing hard on weaknesses or extreme consequences in
    petitioner's theory, rejecting petitioner's answers, or throwing friendly softballs to respondent."""

    harder_on_pet = "harder_on_pet"
    """The Justice is somewhat more skeptical, doubtful, or probing toward petitioner's counsel
    than toward respondent's counsel."""

    balanced_or_unclear = "balanced_or_unclear"
    """The Justice questions both sides with similar skepticism, asks mostly neutral clarifying
    or procedural questions, or does not reveal a clear lean toward either side."""

    harder_on_resp = "harder_on_resp"
    """The Justice is somewhat more skeptical, doubtful, or probing toward respondent's counsel
    than toward petitioner's counsel."""

    much_harder_on_resp = "much_harder_on_resp"
    """The Justice is markedly more skeptical, critical, or hostile toward respondent's counsel
    than toward petitioner's counsel: pressing hard on weaknesses or extreme consequences in
    respondent's theory, rejecting respondent's answers, or throwing friendly softballs to petitioner."""


class JusticeStance(BaseModel):
    harder_on: HarderOn = Field(
        description=(
            "Based strictly on the tone and substance of this Justice's questions to petitioner's "
            "counsel versus respondent's counsel during oral argument, which side is the Justice "
            "more skeptical of?"
        )
    )
