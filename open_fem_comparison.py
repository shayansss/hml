"""Compare ML and HML on a reproducible 2D finite element problem.

Recreating the original experiments requires a detailed Abaqus setup.
This open-source example demonstrates the paper's HML concept through a
simpler elastic slab, combining simulation, training, and held-out evaluation.

Run this file with Python 3.10 and TensorFlow 2.10.1, scikit-fem 11.0.0,
NumPy 1.26.4, SciPy 1.12.0, pandas 2.2.0, matplotlib 3.8.3, and
scikit-learn 1.4.1.post1. The repository's shared TFRecord writer imports
the experiment workflow, which uses these scientific packages.

Install the GNN dependencies in a second environment named hml-gnn:
    conda create -n hml-gnn -c conda-forge python=3.6.13 pip
    conda run -n hml-gnn python -m pip install tensorflow==1.15.0 \
        dm-sonnet==1.35 tensorflow-probability==0.8.0 \
        protobuf==3.19.6 numpy==1.18.5

Set HML_GNN_PYTHON to the legacy Python executable if using another
environment name. Run python open_fem_comparison.py from any directory.

Both networks train on the same 20 HF cases, validate on 10 further loads,
and test on 30 unseen loads on a wider slab. ML receives prescribed
displacements, clamp indicators, and material stiffness. HML receives the
six LF response components. Both predict two displacements and four stresses.

The LF solver uses a homogeneous linear material. The HF solver adds mesh
refinement, heterogeneous stiffness, and a phenomenological strain-stiffening
energy, with a fixed coefficient beta = 100 * mu:
    W(epsilon) = mu * (epsilon:epsilon) + lambda/2 * tr(epsilon)**2
                 + beta/4 * (epsilon:epsilon)**2
Newton iterations enforce equilibrium using the exact consistent tangent.

The raw MSE combines mm and MPa in the same fixed unit convention used for
both models. Tables also report relative global L2 displacement and stress
errors as percentages of the corresponding HF field norm, averaged across
training seeds. LF, ML, and HML are scored on the same cases.
A lower combined MSE can coexist with higher
error in one field, so each field is reported separately.
Checkpoints and TFRecords are held in a temporary directory for each run.

Paper: https://doi.org/10.1016/j.compbiomed.2022.105699
FEM library: https://scikit-fem.readthedocs.io/
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

# Configure the CPU runtime before TensorFlow is imported in either process.
os.environ.update(
    CUDA_VISIBLE_DEVICES="-1",
    TF_CPP_MIN_LOG_LEVEL="3",
    TF_NUM_INTRAOP_THREADS="1",
    TF_NUM_INTEROP_THREADS="1",
    OMP_NUM_THREADS="1",
    TF_ENABLE_ONEDNN_OPTS="0",
)
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
import tensorflow as tf  # noqa: E402
from scipy.sparse.linalg import splu  # noqa: E402
from skfem import (  # noqa: E402
    Basis,
    BilinearForm,
    ElementTriP1,
    ElementVector,
    LinearForm,
    MeshTri,
    asm,
)
from skfem.helpers import ddot, sym_grad, trace  # noqa: E402

from experiment_workflow import _write_split  # noqa: E402

ROOT = Path(__file__).resolve().parent
SEEDS = (17, 29, 53)


def find_gnn_python():
    """Find the legacy interpreter by explicit setting or Conda environment."""
    if os.environ.get("HML_GNN_PYTHON"):
        return [os.environ["HML_GNN_PYTHON"]]
    interpreter = "python.exe" if os.name == "nt" else "bin/python"
    sibling = Path(sys.base_prefix).parent / "hml-gnn" / interpreter
    if sibling.is_file():
        return [str(sibling)]
    conda = os.environ.get("CONDA_EXE") or shutil.which("conda")
    if conda:
        envs = json.loads(
            subprocess.check_output([conda, "env", "list", "--json"])
        )
        for path in envs["envs"]:
            if Path(path).name == "hml-gnn":
                return [str(Path(path) / interpreter)]
    raise RuntimeError(
        "Set HML_GNN_PYTHON to Python with TensorFlow 1 and Sonnet 1."
    )


class Slab:
    """Solve plane-strain equilibrium with linear or stiffening elasticity."""

    def __init__(self, mesh, high_fidelity=False):
        """Factor the stiffness matrix for the prescribed slab mesh."""
        self.mesh = mesh
        self.basis = Basis(mesh, ElementVector(ElementTriP1()))
        self.top = np.flatnonzero(np.isclose(mesh.p[-1], mesh.p[-1].max()))
        self.bottom = np.flatnonzero(np.isclose(mesh.p[-1], 0))
        centers = mesh.p[:, mesh.t].mean(axis=1)
        relative = centers / mesh.p.max(axis=1)[:, None]
        modulus = np.ones(mesh.nelements)
        if high_fidelity:
            # Elementwise modulus at centroids; the inclusion is off-center.
            center = np.array([0.60, 0.52])
            radius = np.sum((relative - center[:, None]) ** 2, axis=0)
            modulus = (
                0.75 + 0.65 * relative[-1] + 0.8 * np.exp(-radius / 0.055)
            )
        nu = 0.30
        self.mu = modulus / (2 * (1 + nu))
        self.lam = modulus * nu / ((1 + nu) * (1 - 2 * nu))
        # A convex quartic strain energy adds material stiffening to HF.
        # Its coefficient is fixed before evaluating the held-out loads.
        self.beta = 100 * self.mu if high_fidelity else np.zeros_like(self.mu)

        @BilinearForm
        def elasticity(u, v, w):
            """Integrate isotropic elastic virtual work on each element."""
            eu, ev = sym_grad(u), sym_grad(v)
            return 2 * self.mu[:, None] * ddot(eu, ev) + self.lam[
                :, None
            ] * trace(eu) * trace(ev)

        self.k = asm(elasticity, self.basis).tocsr()
        constrained = np.r_[self.bottom, self.top]
        self.free = np.setdiff1d(
            np.arange(self.basis.N), self.basis.nodal_dofs[:, constrained]
        )
        self.factor = splu(self.k[self.free][:, self.free].tocsc())
        self.measure = self.basis.dx.sum(axis=1)
        self.max_residual = 0.0

    def solve(self, parameters):
        """Return nodal displacement, element strain and element stress."""
        dx, dy, young = parameters
        u = np.zeros(self.basis.N)
        u[self.basis.nodal_dofs[:, self.top]] = np.array([dx, dy])[:, None]
        rhs = -(self.k @ u)[self.free]
        u[self.free] = self.factor.solve(rhs)
        if np.any(self.beta):
            u = self.equilibrate(u, np.linalg.norm(rhs))
        residual = np.linalg.norm(self.internal_force(u)[self.free])
        self.max_residual = max(
            self.max_residual, residual / np.linalg.norm(rhs)
        )
        assert self.max_residual < 1e-9
        grad = self.basis.interpolate(u).grad[..., 0]
        strain = (grad + grad.swapaxes(0, 1)) / 2
        dilation = strain.trace(axis1=0, axis2=1)
        stress = young * (
            2 * self.mu * strain
            + np.eye(2)[:, :, None] * self.lam * dilation
            + self.beta * np.sum(strain**2, axis=(0, 1)) * strain
        )
        return u[self.basis.nodal_dofs].T, strain, stress

    def internal_force(self, u):
        """Integrate the stress derived from the elastic strain energy."""
        strain = sym_grad(self.basis.interpolate(u))
        stress = (
            2 * self.mu[:, None] * strain
            + np.eye(2)[:, :, None, None] * self.lam[:, None] * trace(strain)
            + self.beta[:, None] * ddot(strain, strain) * strain
        )

        @LinearForm
        def residual(v, w):
            """Evaluate internal virtual work for the current displacement."""
            return ddot(stress, sym_grad(v))

        return asm(residual, self.basis)

    def tangent(self, u):
        """Assemble the exact derivative of the internal force."""
        strain = sym_grad(self.basis.interpolate(u))

        @BilinearForm
        def stiffness(du, v, w):
            """Linearize the quadratic and quartic strain energies."""
            eu, ev = sym_grad(du), sym_grad(v)
            return (
                2 * self.mu[:, None] * ddot(eu, ev)
                + self.lam[:, None] * trace(eu) * trace(ev)
                + self.beta[:, None]
                * (
                    ddot(strain, strain) * ddot(eu, ev)
                    + 2 * ddot(strain, eu) * ddot(strain, ev)
                )
            )

        return asm(stiffness, self.basis).tocsr()

    def equilibrate(self, u, scale):
        """Solve free-DOF equilibrium for the strain-stiffening material."""
        for _ in range(30):
            residual = self.internal_force(u)[self.free]
            if np.linalg.norm(residual) < 1e-10 * scale:
                return u
            tangent = self.tangent(u)[self.free][:, self.free]
            step = splu(tangent.tocsc()).solve(-residual)
            u[self.free] += step
        raise RuntimeError("Strain-stiffening FEM solve did not converge")

    def response_2d(self, parameters):
        """Project plane-strain stresses to nodes and append displacements."""
        u, strain, stress = self.solve(parameters)
        szz = parameters[2] * self.lam * (strain[0, 0] + strain[1, 1])
        fields = np.array([stress[0, 0], stress[1, 1], szz, stress[0, 1]])
        nodal = np.zeros((self.mesh.nvertices, 4))
        weights = np.zeros(self.mesh.nvertices)
        for vertices in self.mesh.t:
            np.add.at(nodal, vertices, self.measure[:, None] * fields.T)
            np.add.at(weights, vertices, self.measure)
        return np.column_stack([u, nodal / weights[:, None]])


def make_2d(width, loads):
    """Solve both fidelities and align GNN records on coarse vertices."""
    mesh = MeshTri.init_tensor(
        np.linspace(0, width, 7), np.linspace(0, 0.55, 5)
    )
    low = Slab(mesh)
    high = Slab(mesh.refined(), high_fidelity=True)
    np.testing.assert_array_equal(high.mesh.p[:, : mesh.nvertices], mesh.p)
    rows = []
    for dx, dy, young in loads:
        params = (dx, dy, young)
        prescribed = np.zeros((mesh.nvertices, 2))
        prescribed[low.top] = [dx, dy]
        fixed = np.isin(np.arange(mesh.nvertices), low.bottom)
        rows.append(
            dict(
                cells=mesh.t.T.astype("int32"),
                world_pos=mesh.p.T,
                mat=np.full((mesh.nvertices, 1), young),
                nodal_disp=prescribed,
                fixed_nodes=fixed[:, None].astype("int32"),
                lf_res=low.response_2d(params),
                hf_res=high.response_2d(params)[: mesh.nvertices],
            )
        )
    # A TFRecord stores one full mesh frame per load.
    return {
        key: np.stack([r[key] for r in rows])[:, None].astype(
            "int32" if key in ("cells", "fixed_nodes") else "float32"
        )
        for key in rows[0]
    }


GRAPH_DRIVER = """
import sys
import numpy as np
import tensorflow.compat.v1 as tf
from gnn import Model, train, eval

seed, name = int(sys.argv[1]), sys.argv[2]
for split in ('train', 'valid', 'test'):
    tf.reset_default_graph()
    tf.set_random_seed(seed)
    np.random.seed(seed)
    model = Model(
        name=name, latent_size=40, num_layers=3, message_passing_steps=3
    )
    checkpoint = 'weights'
    if split == 'train':
        train(
            model, '.', checkpoint, 1e-3,
            n_initial_steps=100, num_training_steps=1000,
        )
    else:
        eval(model, '.', checkpoint, db_key=split)
"""


def response_errors(target, prediction):
    """Measure raw MSE and relative global L2 error for each physical field."""
    diff = np.square(target - prediction)
    metrics = dict(
        mse=diff.mean(),
        displacement_mse=diff[:, :, :2].mean(),
        stress_mse=diff[:, :, 2:].mean(),
    )
    for name, channels in (
        ("displacement", slice(0, 2)),
        ("stress", slice(2, 6)),
    ):
        # Normalize by HF field energy, keeping mm and MPa separate.
        metrics[name + "_rel_pct"] = 100 * np.sqrt(
            diff[:, :, channels].sum()
            / np.square(target[:, :, channels]).sum()
        )
    return metrics


def graph_scores(directory, seed, variant, records, gnn_command):
    """Fit one repository GNN and score its saved predictions by load."""
    env = dict(
        os.environ,
        PYTHONPATH=os.pathsep.join(
            [str(ROOT), os.environ.get("PYTHONPATH", "")]
        ),
        PYTHONDONTWRITEBYTECODE="1",
    )
    run = subprocess.run(
        gnn_command + ["-c", GRAPH_DRIVER, str(seed), variant.lower()],
        cwd=directory,
        env=env,
        capture_output=True,
        text=True,
    )
    if run.returncode:
        raise RuntimeError(run.stdout[-2000:] + run.stderr[-5000:])
    scores = []
    for split in ("valid", "test"):
        with (directory / "weights" / f"evaluation_({split}).npy").open(
            "rb"
        ) as f:
            saved_mse, target, prediction = (np.load(f) for _ in range(3))
        np.testing.assert_array_equal(target, records[split]["hf_res"])
        diff = np.square(target[:, 0] - prediction)
        per_case = diff.mean(axis=(1, 2))
        np.testing.assert_allclose(per_case, saved_mse, rtol=2e-6)
        scores.append(
            dict(
                seed=seed,
                model=variant,
                split=split,
                **response_errors(target[:, 0], prediction),
            )
        )
    return scores


def run_comparison(gnn_command):
    """Compare ML, LF and HML on the strain-stiffening slab."""
    print("\nCase: strain stiffening")
    # Fixed independent loads give disjoint train, validation, and test sets.
    rng = np.random.default_rng(411)
    loads = rng.uniform([-0.045, -0.055, 0.8], [0.045, -0.008, 1.4], (60, 3))
    assert len(np.unique(loads, axis=0)) == 60
    records = {
        "train": make_2d(1.0, loads[:20]),
        "valid": make_2d(1.0, loads[20:30]),
        "test": make_2d(1.35, loads[30:]),
    }
    print(
        "Cases:",
        {split: len(data["hf_res"]) for split, data in records.items()},
    )
    print("LF / HF elements: 48 / 192; graph vertices: 35")
    rows = []
    with tempfile.TemporaryDirectory(prefix="hml_fem_") as tmp:
        directory = Path(tmp)
        features = {
            key: dict(
                shape=list(array.shape[1:]),
                dtype=array.dtype.name,
                type="static",
            )
            for key, array in records["train"].items()
        }
        meta = dict(
            features=features, field_names=list(features), trajectory_length=1
        )
        (directory / "meta.json").write_text(json.dumps(meta))
        for split, data in records.items():
            _write_split(directory, split, data, 0, len(data["hf_res"]))
        for seed in SEEDS:
            for variant in ("ML", "HML"):
                rows.extend(
                    graph_scores(
                        directory, seed, variant, records, gnn_command
                    )
                )
            print(f"Finished seed {seed}", flush=True)

    for split in ("valid", "test"):
        data = records[split]
        rows.append(
            dict(
                seed=-1,
                model="LF",
                split=split,
                **response_errors(data["hf_res"][:, 0], data["lf_res"][:, 0]),
            )
        )
    scores = pd.DataFrame(rows)
    print("\nMean errors (LF is a deterministic solver baseline)")
    print(
        scores.groupby(["split", "model"])[
            ["mse", "displacement_rel_pct", "stress_rel_pct"]
        ]
        .mean()
        .to_string(float_format=lambda value: f"{value:.6g}")
    )
    lf_mse = np.square(
        records["test"]["lf_res"] - records["test"]["hf_res"]
    ).mean()
    print(f"\nUntrained LF test MSE: {lf_mse:.6g}")

    paired = scores.query("split == 'test' and model != 'LF'").pivot(
        index="seed", columns="model", values="mse"
    )[["ML", "HML"]]
    paired["reduction_pct"] = 100 * (1 - paired.HML / paired.ML)
    print("\nPaired test errors on the wider slab")
    print(paired.to_string(float_format=lambda value: f"{value:.6g}"))
    reduction = 100 * (1 - paired.HML.mean() / paired.ML.mean())
    wins = (paired.HML < paired.ML).sum()
    print(
        f"\nHML mean test MSE reduction: {reduction:.1f}%; "
        f"lower error for {wins} of {len(paired)} seeds."
    )
    print(
        "HML mean test MSE reduction relative to LF: "
        f"{100 * (1 - paired.HML.mean() / lf_mse):.1f}%"
    )

    # Strain-stiffening reference: ML MSE ~8.12702e-4, HML ~5.53657e-5,
    # LF ~3.11814e-4. HML reduced MSE by 93.2% vs ML and 82.2% vs LF.
    # Relative stress error: ML 50.81%, LF 32.05%, HML 13.15%.
    # Relative displacement error: ML 48.65%, LF 6.92%, HML 15.11%.
    # All three seeds favored HML over ML in combined test MSE.
    # Hardware and library differences can change the numerical values.


def main():
    """Run the FEM benchmark and print model and solver comparisons."""
    tf.get_logger().setLevel("ERROR")
    gnn_command = find_gnn_python()
    print(
        "GNN interpreter:",
        subprocess.check_output(
            gnn_command + ["--version"], stderr=subprocess.STDOUT, text=True
        ).strip(),
    )
    print("TFRecord writer TensorFlow:", tf.__version__)
    run_comparison(gnn_command)


if __name__ == "__main__":
    main()
