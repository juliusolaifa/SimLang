"""Schedule authenticated looks. Scientific interpretation belongs to the adapter."""

from dataclasses import asdict, dataclass, replace
import hashlib
import json
import re

TERMINAL = frozenset(("PrecisionAchieved", "BudgetExhausted"))


class Refusal(ValueError):
    """The controller cannot safely advance the committed scientific state."""


def require(condition, message):
    if not condition:
        raise Refusal(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def encode(value):
    return (json.dumps(value, sort_keys=True, separators=(",", ":")) + "\n").encode()


def is_digest(value):
    return isinstance(value, str) and re.fullmatch(r"[a-f0-9]{64}", value) is not None


@dataclass(frozen=True)
class Policy:
    campaign: str
    scenario: str
    plan: str
    first_slot: int
    minimum: int
    step: int
    cap: int
    events_per_unit: int

    def __post_init__(self):
        require(self.scenario and is_digest(self.plan), "Missing scenario or exact plan")
        require(0 < self.minimum <= self.cap and 0 < self.step and
                (self.cap - self.minimum) % self.step == 0 and
                self.first_slot >= 0 and self.events_per_unit > 0, "Invalid registered schedule")

    @property
    def identity(self):
        return digest(encode(asdict(self)))


@dataclass(frozen=True)
class Boundary:
    scenario: str
    plan: str
    units: int
    covered: int
    lower: int
    upper: int
    disposition: str
    next_look: int | None
    events: int
    anchor: str

    def check(self, policy):
        require(self.scenario == policy.scenario and self.plan == policy.plan,
                "Unauthorized scenario or plan")
        require(policy.minimum <= self.units <= policy.cap and
                (self.units - policy.minimum) % policy.step == 0, "Off-schedule look")
        require(0 <= self.covered <= self.units and 0 <= self.lower <= self.upper,
                "Invalid independently qualified look")
        require(self.events == self.units * policy.events_per_unit and is_digest(self.anchor),
                "Invalid custody boundary")
        if self.disposition == "AwaitingLook":
            require(self.next_look == self.units + policy.step and self.next_look <= policy.cap,
                    "Next look exceeds the registered budget")
        else:
            require(self.disposition in TERMINAL and self.next_look is None,
                    "Native disposition refuses continuation")
            require(self.disposition != "BudgetExhausted" or self.units == policy.cap,
                    "Maximum-budget termination before registered cap")


@dataclass(frozen=True)
class Lease:
    owner: str
    parent: str
    start: int
    end: int


def start(policy, boundary):
    boundary.check(policy)
    return {"policy": policy.identity, "phase": "ready", "boundary": asdict(boundary),
            "history": [], "lease": None, "evidence": None, "failed": []}


def current(policy, state):
    require(state["policy"] == policy.identity, "Campaign authorization changed")
    b = Boundary(**state["boundary"])
    b.check(policy)
    return b


def claim(policy, state, expected_anchor, owner):
    b = current(policy, state)
    require(state["phase"] == "ready", "Duplicate or uncertain scientific block")
    require(b.anchor == expected_anchor, "Stale or rolled-back continuation anchor")
    require(b.disposition == "AwaitingLook", "Terminal state prohibits dispatch")
    end = policy.first_slot + b.next_look
    lease = Lease(owner, b.anchor, policy.first_slot + b.units, end)
    require(lease.start < end <= policy.first_slot + policy.cap, "Unauthorized dispatch budget")
    return state | {"phase": "claimed", "lease": asdict(lease)}


def begin(state, owner):
    require(state["phase"] == "claimed" and state["lease"]["owner"] == owner,
            "Scientific execution has no live reservation")
    return state | {"phase": "executing"}


def recover(state, new_owner):
    require(state["phase"] == "claimed", "Uncertain work cannot be retried")
    # The durable transition to executing always precedes any scientific operation.
    lease = replace(Lease(**state["lease"]), owner=new_owner)
    return state | {"lease": asdict(lease)}


def retain(state, owner, evidence):
    require(state["phase"] == "executing" and state["lease"]["owner"] == owner,
            "Evidence does not belong to the reserved execution")
    require(evidence.get("owner") == owner and is_digest(evidence.get("sha256")),
            "Execution artifact lacks immutable provenance")
    return state | {"phase": "verifying", "evidence": evidence}


def fail(state, owner, cause, evidence=None):
    require(state["phase"] in {"executing", "verifying"} and state["lease"]["owner"] == owner,
            "Failure has no matching reservation")
    return state | {"phase": "failed", "failed": state["failed"] + [
        {"owner": owner, "cause": cause, "evidence": evidence or state["evidence"]}]}


def accept(policy, state, successor, parent_anchor, verification):
    b = current(policy, state)
    require(state["phase"] == "verifying", "No completed execution to qualify")
    require(parent_anchor == b.anchor == state["lease"]["parent"],
            "Independently verified predecessor differs")
    require(verification.get("execution_sha256") == state["evidence"]["sha256"] and
            verification.get("anchor") == successor.anchor and is_digest(successor.anchor),
            "Independent evidence qualification failed")
    successor.check(policy)
    require(successor.units == b.next_look and successor.units > b.units and
            0 <= successor.covered - b.covered <= successor.units - b.units and
            successor.anchor != b.anchor, "Successor does not close exactly one registered look")
    return state | {"phase": "ready" if successor.disposition == "AwaitingLook" else "terminal",
                    "boundary": asdict(successor),
                    "lease": None, "evidence": None,
                    "history": state["history"] + [{"boundary": asdict(successor),
                        "reservation": state["lease"], "execution": state["evidence"],
                        "verification": verification}]}
