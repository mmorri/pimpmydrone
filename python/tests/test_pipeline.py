"""End-to-end run through the Haskell binaries (skipped when they are absent)."""

import zipfile
from io import BytesIO
from pathlib import Path

import pytest
from fastapi.testclient import TestClient

from fleet import cli, io
from fleet.generate_map import GeneratorConfig, write_workspace
from fleet.optimize import optimize_families_to_file, optimize_file
from fleet.simulate import simulate
from fleet.webapp import create_app

BINARIES = [
    cli.HASKELL_BIN / "coverage-partitioner",
    cli.HASKELL_BIN / "coverage-planner",
]

pytestmark = pytest.mark.skipif(
    not all(b.exists() for b in BINARIES), reason="Haskell binaries not built"
)


@pytest.mark.parametrize("algorithm", ["stc", "boustro"])
@pytest.mark.parametrize("partition", ["region", "strip"])
def test_pipeline_end_to_end(tmp_path: Path, algorithm: str, partition: str) -> None:
    config = GeneratorConfig(
        seed=10,
        width=12,
        height=12,
        obstacle_density=0.15,
        no_fly_count=1,
        depot_count=1,
        battery=60.0,
        takeoff_cost=2.0,
        landing_cost=2.0,
        max_drones=3,
    )
    map_path, params_path = tmp_path / "map.json", tmp_path / "params.json"
    write_workspace(map_path, params_path, config)
    tours_path = cli.plan(
        map_path, params_path, tmp_path / "tours.json", algorithm, partition
    )
    optimized = tmp_path / "tours_optimized.json"
    optimize_file(tours_path, optimized, max_drones=config.max_drones, time_limit=5)
    metrics_path = tmp_path / "metrics.json"
    result = simulate(map_path, params_path, optimized, metrics_path)
    assert result.problems == []
    assert result.ok
    metrics = io.read_json(metrics_path)
    assert metrics["coverage"]["percentage"] == 100.0
    assert 1 <= metrics["drones"]["used"] <= config.max_drones


def test_pipeline_partition_auto_picks_a_family(tmp_path: Path) -> None:
    config = GeneratorConfig(
        seed=11,
        width=12,
        height=12,
        obstacle_density=0.1,
        no_fly_count=0,
        depot_count=1,
        battery=80.0,
        max_drones=3,
    )
    map_path, params_path = tmp_path / "map.json", tmp_path / "params.json"
    write_workspace(map_path, params_path, config)
    families = cli.plan_partition_families(
        map_path, params_path, tmp_path, algorithm="auto"
    )
    assert set(families) == {"region", "strip"}
    optimized = tmp_path / "tours_optimized.json"
    pick = optimize_families_to_file(
        families,
        optimized,
        max_drones=config.max_drones,
        time_limit=5,
        mode="columns",
        deconflict=True,
    )
    assert pick.family in {"region", "strip"}
    cli.promote_partition_family(tmp_path, pick.family)
    assert (tmp_path / "tours_initial.json").exists()
    assert (tmp_path / "regions.json").exists()
    result = simulate(
        map_path,
        params_path,
        optimized,
        tmp_path / "metrics.json",
        skipped_path=tmp_path / "skipped.json",
    )
    assert result.ok, result.problems


def test_pipeline_with_two_depots(tmp_path: Path) -> None:
    config = GeneratorConfig(
        seed=21,
        width=15,
        height=10,
        obstacle_density=0.1,
        no_fly_count=0,
        depot_count=2,
    )
    map_path, params_path = tmp_path / "map.json", tmp_path / "params.json"
    write_workspace(map_path, params_path, config)
    tours_path = cli.plan(map_path, params_path, tmp_path / "tours.json")
    optimized = tmp_path / "tours_optimized.json"
    optimize_file(tours_path, optimized, max_drones=config.max_drones, time_limit=5)
    result = simulate(map_path, params_path, optimized, tmp_path / "metrics.json")
    assert result.ok, result.problems


def test_api_plans_a_ranch_per_field() -> None:
    client = TestClient(create_app())
    res = client.post(
        "/api/plan-ranch",
        json={
            "field_ids": ["dwr_2023_1020339", "csb_2024_271724010507790"],
            "accepted_disclaimer": True,
        },
    )
    assert res.status_code == 200, res.text
    body = res.json()
    assert body["ok"] is True
    assert body["field_count"] == 2
    folders = {row["folder"] for row in body["fields"]}
    styles = {row["folder"]: row["flight_style"] for row in body["fields"]}
    assert styles["california/almonds/dwr_2023_1020339"] == "orchard"
    assert styles["minnesota/corn/csb_2024_271724010507790"] == "open-field"
    assert "california/almonds/dwr_2023_1020339" in folders
    assert "minnesota/corn/csb_2024_271724010507790" in folders
    assert all(row["coverage_pct"] == 100 for row in body["fields"])
    bundle = client.get(body["bundle_url"])
    assert bundle.status_code == 200
    archive = zipfile.ZipFile(BytesIO(bundle.content))
    names = archive.namelist()
    assert any(
        name.endswith("california/almonds/dwr_2023_1020339/missions/SAFETY_REPORT.md")
        or "california/almonds/dwr_2023_1020339/" in name
        for name in names
    )
    assert any("minnesota/corn/csb_2024_271724010507790/" in name for name in names)
    assert any(name.endswith("ranch.json") for name in names)
