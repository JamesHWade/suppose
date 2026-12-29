"""Check signal recovery on EPFL teaching spectra, outside the synthetic planner.

Run with a directory of pinned public files (see nmr-blind-step.md). The optional
--download flag fetches missing files. No spectra or rates enter a Suppose record.
"""

import argparse
import hashlib
import json
import re
import warnings
from pathlib import Path
from urllib.parse import quote
from urllib.request import urlopen

import numpy as np
from nmrglue.fileio import jcampdx
from rdkit import Chem
from scipy.signal import find_peaks

REVISION = "b81dd653b1d686e6e2e4a452add00af7baa8cbda"
SOURCE = (
    f"https://raw.githubusercontent.com/nmrdata/nmr-dataset-apprentis-full/{REVISION}"
)
# The simple series, restricted to molecules with a hydrogen on every carbon.
EXERCISES = {1: 20, 2: 40, 6: 90, 7: 100, 8: 140, 11: 190, 13: 260}
FILES = ("structure.mol", "13cdec.jdx", "hsqc.jdx", "hmbc.jdx")
MANIFEST = Path(__file__).with_name("nmr-public-inputs.json")


def inputs(folder, download):
    hashes = json.loads(MANIFEST.read_text())
    for number, prefix in EXERCISES.items():
        files = {}
        for name in FILES:
            key = f"{number}-{name}"
            path = folder / key
            if download and not path.exists():
                remote = quote(f"20_simple/{prefix}_Exercise {number}/{name}")
                with urlopen(f"{SOURCE}/{remote}", timeout=90) as response:
                    data = response.read()
                if hashlib.sha256(data).hexdigest() != hashes[key]:
                    raise ValueError(f"Unexpected download for {key}")
                with path.open("xb") as f:
                    f.write(data)
            if hashlib.sha256(path.read_bytes()).hexdigest() != hashes[key]:
                raise ValueError(f"Different input for {key}")
            files[name] = path
        yield number, files


def axis(d, i):
    n = int(d["$SI"][i])
    step = float(d["$SWP"][i]) / float(d["$SF"][i]) / n
    return float(d["$OFFSET"][i]) - np.arange(n) * step


def reference(path):
    d, (signal, _) = jcampdx.read(str(path))
    carbon = axis(d, 0)
    peaks, _ = find_peaks(signal, height=0.10 * signal.max(), distance=40)
    ppm = carbon[peaks]
    return np.sort(ppm[(ppm >= 5) & (ppm <= 155) & (abs(ppm - 77) > 1)])


def plane(path, min_percent):
    # nmrglue 0.12 reads 1D data. Decode each Bruker real 2D page as one
    # compressed trace and check it against the dimensions and checkpoints.
    (d,) = jcampdx._parsejcampdx(str(path))
    h, c = axis(d, 0), axis(d, 1)
    if [s.strip() for s in d["$NUC1"]] != ["<1H>", "<13C>"]:
        raise ValueError(f"Unexpected axes in {path}")
    z = np.stack([jcampdx._parse_data(row)[0] for row in d["DATATABLE"]])
    first = [float(row.split(",")[-1]) for row in d["FIRST"][1:]]
    last = float(d["LAST"][0].split(",")[-1])
    if (
        z.shape != (len(c), len(h))
        or not np.array_equal(z[:, 0], first)
        or z[-1, -1] != last
    ):
        raise ValueError(f"Corrupt JCAMP pages in {path}")
    intensity = np.abs(z - np.median(z))
    noise = 1.4826 * np.median(intensity)
    cutoff = max(12 * noise, min_percent / 100 * intensity.max())

    def locate(carbon, proton=None):
        rows = np.abs(c - carbon) <= 0.40
        cols = (h >= 0.4) & (h <= 9) if proton is None else abs(h - proton) <= 0.075
        trace = intensity[np.ix_(rows, cols)].max(axis=0)
        if trace.max() > cutoff:
            return float(h[cols][trace.argmax()])
        return None

    return locate


def groups(mol):
    ranks = Chem.CanonicalRankAtoms(mol, breakTies=False)
    sites = {}
    for atom in mol.GetAtoms():
        if atom.GetAtomicNum() == 6:
            if not atom.GetTotalNumHs():
                raise ValueError("Expected only protonated carbons")
            i = atom.GetIdx()
            sites.setdefault(ranks[i], []).append(i)
    return list(sites.values())


def all_connected(mol, sites):
    # For these structures, any two distinct carbon groups have a two- or
    # three-bond H-to-C path. No assignment based on the HMBC being tested.
    distances = Chem.GetDistanceMatrix(mol)
    return all(
        np.min(distances[np.ix_(a, b)]) <= 2 for a in sites for b in sites if a != b
    )


def inspect(number, files, min_percent):
    identifiers = set()
    for name in FILES[1:]:
        with files[name].open("rb") as f:
            header = f.read(8192)
        if b"##.SOLVENT NAME= CDCl3" not in header:
            raise ValueError(f"Unexpected solvent, exercise {number}")
        identifiers.add(re.search(rb"\w+_reference_[0-9-]+", header)[0])
    if len(identifiers) != 1:
        raise ValueError(f"Different samples, exercise {number}")
    mol = Chem.MolFromMolFile(str(files["structure.mol"]))
    sites = groups(mol)
    carbon = reference(files["13cdec.jdx"])
    result = {
        "exercise": number,
        "structure": Chem.MolToSmiles(mol),
        "sites": len(sites),
        "carbon_ppm": carbon.round(3).tolist(),
    }
    if len(carbon) != len(sites) or np.min(np.diff(carbon)) <= 0.8:
        return dict(result, excluded="Unresolved carbon reference")
    hsqc = plane(files["hsqc.jdx"], min_percent)
    anchors = [hsqc(c) for c in carbon]
    result["hsqc_proton_ppm"] = [
        round(h, 4) if h is not None else None for h in anchors
    ]
    # Negative control at an offset carbon position, away from all references.
    controls = {
        j: c + 5
        for j, c in enumerate(carbon)
        if np.min(abs(carbon - (c + 5))) > 0.8 and abs(c + 5 - 77) > 1.4
    }
    result["HSQC"] = [sum(h is not None for h in anchors), len(carbon)]
    hits = [round(c, 3) for c in controls.values() if hsqc(c) is not None]
    result["hsqc_control_hits_ppm"] = hits
    result["HSQC_control"] = [len(hits), len(controls)]
    if not all_connected(mol, sites):
        return dict(result, hmbc_excluded="Would need atom assignments")
    if None in anchors:
        return dict(result, hmbc_excluded="Missing HSQC anchor")
    hmbc = plane(files["hmbc.jdx"], min_percent)
    pairs = []
    for i, h in enumerate(anchors):
        if any(abs(h - other) <= 0.15 for j, other in enumerate(anchors) if i != j):
            continue
        for j, c in enumerate(carbon):
            if j != i:
                pairs.append([i, j, hmbc(c, h) is not None])
    offsets = [hmbc(controls[j], anchors[i]) for i, j, _ in pairs if j in controls]
    result["HMBC_control"] = [sum(hit is not None for hit in offsets), len(offsets)]
    result["hmbc_pairs"] = pairs
    result["HMBC"] = [sum(hit for _, _, hit in pairs), len(pairs)]
    return result


def compare_hsqc(row):
    """Compare the retained site coordinates with the frozen service scorer."""
    from measure_methods.nmr.forward import simulate_nmr_1d_2d
    from measure_methods.nmr.multimodal import score_measured_2d_planes
    from measure_methods.nmr.solvents import resolve_solvent

    solvent, _ = resolve_solvent("CDCl3")
    prediction = simulate_nmr_1d_2d(
        row["structure"], solvent=solvent, engine="physics_fallback"
    )["correlations_2d"]
    peaks = [
        {"f1_ppm": c, "f2_ppm": h}
        for c, h in zip(row["carbon_ppm"], row["hsqc_proton_ppm"], strict=True)
        if h is not None
    ]
    plane = {"experiment": "HSQC", "sign_convention": "unsigned", "cross_peaks": peaks}
    score = score_measured_2d_planes(prediction, [plane])["planes"][0]
    # Each carbon contributes at most one observed site. This cannot distinguish
    # two protons on the same carbon, even if the simulator predicts both.
    return [score.get("n_matched_obs", 0), len(prediction["hsqc"])]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("--download", action="store_true")
    parser.add_argument(
        "--min-percent",
        type=float,
        default=1.0,
        help="Minimum intensity as a percentage of the plane maximum",
    )
    parser.add_argument(
        "--compare",
        action="store_true",
        help="Also match HSQC site coordinates with measure-service",
    )
    args = parser.parse_args()
    if not 0 < args.min_percent < 100:
        parser.error("--min-percent must be between 0 and 100")
    if args.download:
        args.folder.mkdir(parents=True, exist_ok=True)
    with warnings.catch_warnings():
        warnings.filterwarnings(
            "ignore", message="JCAMP-DX key without value: (TITLE|\\$RELAX)$"
        )
        results = [
            inspect(n, files, args.min_percent)
            for n, files in inputs(args.folder, args.download)
        ]
    keys = ["HSQC", "HSQC_control", "HMBC", "HMBC_control"]
    if args.compare:
        keys.append("matched_HSQC_predictions")
        for row in results:
            if "HSQC" in row:
                row["matched_HSQC_predictions"] = compare_hsqc(row)
    totals = {
        key: np.sum([r[key] for r in results if key in r], axis=0).tolist()
        for key in keys
    }
    print(
        json.dumps(
            {
                "revision": REVISION,
                "min_percent": args.min_percent,
                "totals": totals,
                "results": results,
            },
            indent=2,
        )
    )


if __name__ == "__main__":
    main()
