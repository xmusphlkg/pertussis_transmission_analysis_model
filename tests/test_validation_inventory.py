from __future__ import annotations

from pathlib import Path

import pytest

from src_python.utils import validation


EXPECTED_SIMULATE_SUMMARY_STEMS = (
    "baseline_timeseries",
    "vaccine_scenarios",
    "resistance_scenarios",
    "reporting_scenarios",
    "country_scenarios",
    "veinf_resistance_grid",
    "fitness_resistance_grid",
    "intervention_scenarios",
    "routine_timeliness_sensitivity",
    "sensitivity_runs",
    "immunity_sensitivity",
    "resistance_fitness_sensitivity",
)
EXPECTED_SIMULATE_RUNNER_FRAGMENTS = {
    "baseline_timeseries": "run_baseline",
    "country_scenarios": "run_country_scenarios",
    "vaccine_scenarios": "run_vaccine_scenarios",
    "resistance_scenarios": "run_resistance_scenarios",
    "reporting_scenarios": "run_reporting_scenarios",
    "veinf_resistance_grid": "run_heatmap_grid",
    "fitness_resistance_grid": "run_fitness_grid",
    "intervention_scenarios": "run_intervention_scenarios",
    "routine_timeliness_sensitivity": "run_routine_timeliness_sensitivity",
    "sensitivity_runs": "run_sensitivity",
    "immunity_sensitivity": "run_immunity_sensitivity",
    "resistance_fitness_sensitivity": "run_resistance_fitness_sensitivity",
}


def test_core_validation_stems_match_makefile_simulate_outputs() -> None:
    makefile = Path("Makefile").read_text(encoding="utf-8")

    assert validation.CORE_OUTPUT_STEMS == EXPECTED_SIMULATE_SUMMARY_STEMS
    assert "bayesian_uncertainty" not in validation.CORE_OUTPUT_STEMS
    assert validation.OPTIONAL_EXISTING_OUTPUT_STEMS == ("bayesian_uncertainty",)
    for stem in EXPECTED_SIMULATE_SUMMARY_STEMS:
        assert EXPECTED_SIMULATE_RUNNER_FRAGMENTS[stem] in makefile


def test_validate_main_output_windows_requires_core_summaries(monkeypatch, tmp_path) -> None:
    monkeypatch.setattr(validation, "CORE_OUTPUT_STEMS", ("missing_core",))
    monkeypatch.setattr(validation, "OPTIONAL_EXISTING_OUTPUT_STEMS", ())
    monkeypatch.setattr(validation, "project_path", lambda *parts: tmp_path.joinpath(*parts))

    with pytest.raises(AssertionError, match="Missing required core summary output"):
        validation.validate_main_output_windows()


def test_validate_main_output_windows_skips_missing_optional_summaries(monkeypatch, tmp_path) -> None:
    monkeypatch.setattr(validation, "CORE_OUTPUT_STEMS", ())
    monkeypatch.setattr(validation, "OPTIONAL_EXISTING_OUTPUT_STEMS", ("bayesian_uncertainty",))
    monkeypatch.setattr(validation, "project_path", lambda *parts: tmp_path.joinpath(*parts))

    validation.validate_main_output_windows()
