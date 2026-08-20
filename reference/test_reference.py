"""Self-checks for the pure-Python FSRS-7 reference.

The reference is the source of truth for the golden vectors that the Haskell
test suite is measured against, so it gets a few checks of its own. These are
the model's structural invariants, not a second copy of the Haskell suite:
enough to catch a transcription typo before it is baked into GoldenData.hs.

No test framework needed. Run from the repository root:

    python3 reference/test_reference.py
"""

import math
import os
import random
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

from fsrs7_reference import (  # noqa: E402
    DEFAULT_PARAMETERS,
    LOWER_BOUNDS,
    MAX_DIFFICULTY,
    MIN_DIFFICULTY,
    STABILITY_MAX,
    STABILITY_MIN,
    UPPER_BOUNDS,
    forgetting_curve,
    initial_difficulty,
    next_difficulty,
    next_interval,
    step,
    transition_function,
)

ORDERING_CONSTRAINTS = [(0, 1), (1, 2), (2, 3), (27, 28), (29, 30)]
RATINGS = [1, 2, 3, 4]


def parameter_sets(count, seed):
    """The defaults plus `count` random vectors from inside the valid box."""
    rng = random.Random(seed)
    yield DEFAULT_PARAMETERS
    for _ in range(count):
        w = [rng.uniform(lo, hi) for lo, hi in zip(LOWER_BOUNDS, UPPER_BOUNDS)]
        for i, j in ORDERING_CONSTRAINTS:
            w[j] = max(w[j], w[i])
        yield w


def sample_states(seed):
    rng = random.Random(seed)
    for _ in range(40):
        s = math.exp(rng.uniform(math.log(STABILITY_MIN), math.log(STABILITY_MAX)))
        d = rng.uniform(MIN_DIFFICULTY, MAX_DIFFICULTY)
        dt = 0.0 if rng.random() < 0.2 else math.exp(rng.uniform(math.log(1 / 86400), math.log(3650)))
        yield s, d, dt


# ---------------------------------------------------------------------------


def test_parameter_vector_is_well_formed():
    assert len(DEFAULT_PARAMETERS) == 35, len(DEFAULT_PARAMETERS)
    assert len(LOWER_BOUNDS) == 35 and len(UPPER_BOUNDS) == 35
    for i, (lo, hi) in enumerate(zip(LOWER_BOUNDS, UPPER_BOUNDS)):
        assert lo <= hi, f"bound {i} is inverted: {lo} > {hi}"
    for i, w in enumerate(DEFAULT_PARAMETERS):
        assert LOWER_BOUNDS[i] <= w <= UPPER_BOUNDS[i], f"default w{i} = {w} is out of bounds"
    for i, j in ORDERING_CONSTRAINTS:
        assert DEFAULT_PARAMETERS[i] <= DEFAULT_PARAMETERS[j], f"w{i} > w{j}"


def test_nothing_is_forgotten_immediately():
    for w in parameter_sets(20, seed=1):
        for s in (STABILITY_MIN, 1.0, 37.0, STABILITY_MAX):
            assert forgetting_curve(w, 0.0, s) == 1.0


def test_retrievability_is_a_decreasing_probability():
    for w in parameter_sets(40, seed=2):
        for s, _, dt in sample_states(seed=3):
            r = forgetting_curve(w, dt, s)
            assert 0.0 < r <= 1.0, r
            assert forgetting_curve(w, dt + 1e-3, s) <= r


def test_base_weights_are_the_recall_probability_at_t_equals_s():
    # Give both power laws the same base and the mixture collapses to it.
    for base in (0.5, 0.85):
        w = list(DEFAULT_PARAMETERS)
        w[29] = w[30] = base
        for s in (0.5, 1.0, 37.0, 1000.0):
            assert abs(forgetting_curve(w, s, s) - base) < 1e-12


def test_intervals_land_on_the_desired_retention():
    for w in parameter_sets(20, seed=4):
        for dr in (0.7, 0.8, 0.9, 0.95, 0.99):
            for s in (0.01, 1.0, 37.0, 1000.0):
                t = next_interval(w, dr, s)
                if t <= 1 / 86400 or t >= 36500:
                    continue  # saturated, cannot hit the target
                assert abs(forgetting_curve(w, t, s) - dr) < 1e-9


def test_a_better_rating_is_never_worse_for_the_card():
    for w in parameter_sets(40, seed=5):
        for s, d, dt in sample_states(seed=6):
            outcomes = [step(w, (s, d), dt, g) for g in RATINGS]
            stabilities = [new_s for new_s, _ in outcomes]
            difficulties = [new_d for _, new_d in outcomes]
            assert stabilities == sorted(stabilities), stabilities
            assert difficulties == sorted(difficulties, reverse=True), difficulties


def test_remembering_helps_and_forgetting_does_not():
    for w in parameter_sets(40, seed=7):
        for s, d, dt in sample_states(seed=8):
            for g in (2, 3, 4):
                assert step(w, (s, d), dt, g)[0] >= s * (1 - 1e-12)
            assert step(w, (s, d), dt, 1)[0] <= s * (1 + 1e-12)


def test_the_state_stays_in_range():
    for w in parameter_sets(40, seed=9):
        for s, d, dt in sample_states(seed=10):
            for g in RATINGS:
                new_s, new_d = step(w, (s, d), dt, g)
                assert STABILITY_MIN <= new_s <= STABILITY_MAX, new_s
                assert MIN_DIFFICULTY <= new_d <= MAX_DIFFICULTY, new_d
            first_s, first_d = step(w, None, 0.0, g)
            assert first_s == min(max(w[g - 1], STABILITY_MIN), STABILITY_MAX)
            assert MIN_DIFFICULTY <= first_d <= MAX_DIFFICULTY


def test_difficulty_reverts_towards_an_easy_first_review():
    # A Good review leaves the rating delta at zero, so all that is left is the
    # 1% pull towards init_d(4). Iterating it therefore converges on exactly
    # that anchor, which pins down which rating the anchor is taken from.
    for w in parameter_sets(10, seed=12):
        anchor = min(max(initial_difficulty(w, 4), MIN_DIFFICULTY), MAX_DIFFICULTY)
        for start in (MIN_DIFFICULTY, 5.0, MAX_DIFFICULTY):
            d = start
            for _ in range(3000):
                d = min(max(next_difficulty(w, d, 3), MIN_DIFFICULTY), MAX_DIFFICULTY)
            assert abs(d - anchor) < 1e-9, (d, anchor)


def test_the_transition_function_is_a_weight():
    for w in parameter_sets(40, seed=11):
        assert transition_function(w, 0.0) == 1 - w[26]
        assert transition_function(w, 3650.0) == 1.0
        previous = -1.0
        for dt in (0.0, 1 / 86400, 0.01, 0.5, 1.0, 10.0, 3650.0):
            c = transition_function(w, dt)
            assert 0.0 <= c <= 1.0, c
            assert c >= previous
            previous = c


# ---------------------------------------------------------------------------


def main():
    checks = [(name, fn) for name, fn in sorted(globals().items()) if name.startswith("test_")]
    failed = 0
    for name, check in checks:
        try:
            check()
        except AssertionError as error:
            failed += 1
            print(f"FAIL {name}: {error}")
        else:
            print(f"ok   {name}")
    print(f"\n{len(checks) - failed} of {len(checks)} checks passed")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
