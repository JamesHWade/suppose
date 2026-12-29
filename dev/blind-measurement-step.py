"""Replay one synthetic planner example using a temporary campaign on loopback."""

import argparse
import asyncio
import json
import os
import socket
import subprocess
import tempfile
from contextlib import asynccontextmanager
from pathlib import Path

import uvicorn


@asynccontextmanager
async def local_planner(scratch):
    from bo_mcp_server.crucible.web import Config, create_app

    with socket.socket() as sock:
        sock.bind(("127.0.0.1", 0))
        sock.listen()
        base = f"http://127.0.0.1:{sock.getsockname()[1]}"
        app = create_app(Config(base, scratch / "proposals.sqlite"))
        server = uvicorn.Server(
            uvicorn.Config(app, log_level="warning", access_log=False)
        )
        task = asyncio.create_task(server.serve(sockets=[sock]))
        try:
            async with asyncio.timeout(30):
                while not server.started:
                    if task.done():
                        await task
                        raise RuntimeError("The local planner did not start.")
                    await asyncio.sleep(0.01)
            yield app.state.service, base + "/api/v1/"
        finally:
            server.should_exit = True
            await task


async def replay(folder, case, stop, scratch):
    # Set these before importing any planner module, including its test fixtures.
    os.environ["DATABASE_URL"] = "sqlite+aiosqlite:///:memory:"
    os.environ["USE_ALEMBIC"] = "false"
    from bo_mcp_server.crucible.reviewed_measurement import Policy, propose, sha256
    from tests.crucible import test_reviewed_measurement as examples

    # Use the planner's own loss tables, rates and synthetic owner/contributor/viewer.
    # --stop selects the high-cost policy. Only the planner decides what to do.
    (scenario,) = (
        row
        for row in examples.THREE_PACKAGE_CASES
        if row[0] == case and (row[-1] == "none") == stop
    )
    _, weights, loss, unit, cost, rate, limits, expected = scenario
    rule = {
        "loss": loss,
        "loss_unit": unit,
        "cost_unit": cost,
        "loss_per_unit": rate,
        "limits": limits,
        "conversion_basis": "Synthetic tradeoff.",
    }
    measure = Path(os.environ["MEASURE"])
    suppose = Path(__file__).resolve().parents[1]
    folder.mkdir()
    menu, belief = await examples._prepare_step(measure, suppose, folder, case, weights)
    offer = json.loads(menu)
    choice = propose(menu, belief, Policy(**rule))
    chosen = json.loads(choice)["experiment"]
    if chosen != expected:
        raise RuntimeError(
            f"Expected {expected}, planner chose {chosen}. Nothing opened."
        )
    (folder / "policy.json").write_bytes(json.dumps(rule).encode())
    (folder / "choice.json").write_bytes(choice.encode())

    async with local_planner(scratch) as (service, url):
        ids = [e["id"] for e in offer["experiments"]]
        spec = examples.campaign(ids, unit=unit, name=offer["question"])
        owner, author, viewer, _, cid = await examples.team(service, spec)
        scope = {"campaign_id": cid}
        intent = await examples.ok(service, owner, "bo_get_intent", scope)
        review = examples.review(
            intent, menu, belief, choice, rule, question=offer["question"]
        )
        text = json.dumps(review)
        (folder / "review.json").write_bytes(text.encode())
        draft = await examples.drafted(service, author, review, scope)
        receipt = await examples.linked(service, owner, draft)
        if receipt["review_sha256"] != sha256(text):
            raise RuntimeError("The receipt names a different review.")
        (folder / "receipt.json").write_bytes(json.dumps(receipt).encode())

        # Only the simulator sees the sealed file. Even a stop requires verification.
        code, message, error = await examples._simulator(
            measure,
            folder,
            "reveal",
            "offer.json",
            "choice.json",
            measure / "examples" / f"{case}_sealed.json",
            "outcomes",
            "--review",
            "review.json",
            "--receipt",
            "receipt.json",
            "--planner-url",
            url,
            key=viewer.name,
        )
        if code:
            raise RuntimeError(error)

    if chosen == "none":
        if (folder / "outcomes").exists() or not message.startswith(
            "No experiment was chosen"
        ):
            raise RuntimeError("Expected a stop without an outcome.")
        print(message)
        return

    seen = (folder / "outcomes" / f"{sha256(menu)}.json").read_bytes()
    outcome = json.loads(seen)
    if any(
        outcome[field] != receipt[field] for field in ("review_sha256", "receipt_id")
    ):
        raise RuntimeError("The outcome names a different approval.")
    (folder / "outcome.json").write_bytes(seen)
    for stage in ("update", "inspect"):
        await asyncio.to_thread(
            subprocess.run,
            ["Rscript", "--vanilla", "dev/verify-candidate-support.R", stage, folder],
            cwd=suppose,
            check=True,
        )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "folder", type=Path, help="new directory for the exchange files"
    )
    parser.add_argument(
        "--case", choices=["nmr_blind_step", "batch_identity"], default="nmr_blind_step"
    )
    parser.add_argument("--stop", action="store_true", help="use the high-cost example")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as tmp:
        asyncio.run(replay(args.folder.absolute(), args.case, args.stop, Path(tmp)))
