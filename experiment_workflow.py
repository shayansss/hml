"""Run the simulations, fit the surrogates, and write the paper reports."""

import json
import os
import pickle
import subprocess
import tempfile
from pathlib import Path
from shutil import copyfile, which

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import tensorflow as tf
from matplotlib.ticker import PercentFormatter
from sklearn.model_selection import train_test_split
from sklearn.preprocessing import StandardScaler
from tensorflow.keras import callbacks, layers, models, optimizers

SOURCE_DIR = Path(__file__).resolve().parent
TRAINING_SAMPLES = (4, 9, 14, 20)
# Flags follow the gnn.py CLI order: HF inputs, prescribed displacement,
# fixed-node indicators, and material parameters.
GNN_CASES = (
    ("ML model", "ml", (False, True, True, True)),
    ("HML model", "hml", (False, False, False, False)),
    ("HML model (with HF inputs)", "hml", (True, False, False, False)),
)


def _run_abaqus(executable, workdir, script, *args):
    """Run a repository script with Abaqus and write its outputs to workdir."""
    env = dict(os.environ, HML_SOURCE_DIR=str(SOURCE_DIR))
    # Windows Abaqus installations expose the launcher as abaqus.bat.
    launcher = which(executable) or executable
    subprocess.run(
        [launcher, "cae", "noGUI=" + str(SOURCE_DIR / script), "--", *args],
        cwd=str(workdir),
        env=env,
        check=True,
    )


def _write_runtime_results(workdir):
    """Plot paired HF/LF runtime ratios and tabulate the original timings."""

    def read_times(path):
        """Read runtimes as a vector, including a one-sample CSV."""
        return np.atleast_1d(
            np.loadtxt(str(path), delimiter=",", dtype=np.float32)
        )

    datasets = [
        workdir / "gnn_datasets" / name for name in ("Model-1", "Model-2")
    ]
    lf_2d, hf_2d = (
        np.concatenate(
            [
                read_times(directory / ("time_%s.csv" % fidelity))
                for directory in datasets
            ]
        )
        for fidelity in ("lf", "hf")
    )
    hf_3d_path = workdir / "time_output_3d_highfidelity.csv"
    if not hf_3d_path.is_file():
        # Support the earlier filename for high-fidelity runtimes.
        hf_3d_path = workdir / "time_input_3d.csv"
    hf_3d = read_times(hf_3d_path)
    lf_3d = read_times(workdir / "time_output_3d_lowfidelity.csv")

    columns = pd.MultiIndex.from_product(
        [("LF", "HF"), ("Min", "Sec")], names=["Model type", "Runtime"]
    )
    ratios = []
    tables = []
    for label, lf, hf in (("2D", lf_2d, hf_2d), ("3D", lf_3d, hf_3d)):
        if lf.shape != hf.shape or np.any(lf <= 0):
            raise ValueError(
                "%s runtime data must contain paired times and "
                "positive LF times" % label
            )
        # Compare each load against its own LF runtime before combining loads.
        ratios.append((hf - lf) / lf)
        minutes_lf, seconds_lf = np.divmod(lf.astype(int), 60)
        minutes_hf, seconds_hf = np.divmod(hf.astype(int), 60)
        rows = np.column_stack(
            (minutes_lf, seconds_lf, minutes_hf, seconds_hf)
        )
        index = ["%s sample %d" % (label, i) for i in range(1, len(lf) + 1)]
        tables.append(pd.DataFrame(rows, index=index, columns=columns))

    figure, axis = plt.subplots(figsize=(6, 5))
    axis.violinplot(ratios, showmedians=True)
    axis.set_xticks([1, 2])
    axis.set_xticklabels(["2D simulation", "3D simulation"])
    axis.tick_params(axis="x", labelsize=17)
    axis.set_ylim(0, np.max(np.concatenate(ratios)) + 0.5)
    axis.set_ylabel("HF runtime increase relative to LF")
    axis.yaxis.set_major_formatter(PercentFormatter(xmax=1))
    figure.tight_layout()
    figure.savefig(str(workdir / "comparison.pdf"), dpi=500)
    plt.close(figure)
    (workdir / "runtimes.tex").write_text(
        pd.concat(tables).to_latex(), encoding="utf-8"
    )


def _load_2d_samples(directory):
    """Read CSV fields as arrays with a common, shuffled sample axis."""
    with (directory / "meta.json").open() as stream:
        meta = json.load(stream)
    count = meta["total_num_samples"]
    # Share one permutation so mesh, boundary conditions, and responses
    # remain paired when the dataset is split.
    order = np.random.RandomState(40).permutation(count)
    features = {}
    for name in meta["field_names"]:
        field = meta["features"][name]
        dtype = np.dtype(field["dtype"])
        # Abaqus writes integer fields in scientific notation via np.savetxt.
        csv_dtype = np.float64 if np.issubdtype(dtype, np.integer) else dtype
        values = np.loadtxt(
            str(directory / (name + ".csv")), delimiter=",", dtype=csv_dtype
        )
        values = values.astype(dtype, copy=False)
        if name == "cells":
            # Abaqus node labels start at one. Graph indices start at zero.
            values -= 1
        features[name] = values.reshape((count, *field["shape"]))[order]
    return features


def _write_split(directory, split, features, start, end):
    """Write samples in [start, end) using the raw dtypes in meta.json."""
    if end > len(next(iter(features.values()))):
        raise ValueError(
            "%s has too few samples for the %s split" % (directory, split)
        )
    with tf.io.TFRecordWriter(
        str(directory / (split + ".tfrecord"))
    ) as writer:
        for i in range(start, end):
            # Store raw bytes so the graph reader can use the original dtype
            # and reconstruct the frame and entity axes from meta.json.
            row = {
                name: tf.train.Feature(
                    bytes_list=tf.train.BytesList(value=[values[i].tobytes()])
                )
                for name, values in features.items()
            }
            example = tf.train.Example(features=tf.train.Features(feature=row))
            writer.write(example.SerializeToString())


def _run_2d(workdir, gnn_python, evaluate_only=False):
    """Evaluate the 2D GNNs, fitting fresh checkpoints unless reusing them."""
    in_domain, out_of_domain = (
        workdir / "gnn_datasets" / name for name in ("Model-1", "Model-2")
    )
    train_samples = _load_2d_samples(in_domain)
    # Training uses prefixes of the first 20 in-domain samples. Keep
    # validation and out-of-domain test sets fixed for every configuration.
    _write_split(in_domain, "valid", train_samples, 20, 30)
    _write_split(out_of_domain, "test", _load_2d_samples(out_of_domain), 0, 10)

    figure, axes = plt.subplots(1, 2, figsize=(15, 6))
    result_rows = {}
    for model_number, (steps, message_steps, rate) in enumerate(
        ((1000, 3, 1e-3), (8000, 6, 1e-4)), start=1
    ):
        model_results = {}
        scores = {
            label: {"valid": [], "test": []} for label, _, _ in GNN_CASES
        }
        for count in TRAINING_SAMPLES:
            print(
                "2D model %d with %d training samples" % (model_number, count),
                flush=True,
            )
            _write_split(in_domain, "train", train_samples, 0, count)
            experiment_id = "%d_%d" % (count, steps)
            checkpoints = [
                label + "_" + experiment_id for label, _, _ in GNN_CASES
            ]
            for split, directory, training_args in (
                ("train", in_domain, ["100", str(steps), str(rate)]),
                ("train", in_domain, []),
                ("valid", in_domain, []),
                ("test", out_of_domain, []),
            ):
                if training_args and evaluate_only:
                    continue
                for (label, name, flags), checkpoint in zip(
                    GNN_CASES, checkpoints
                ):
                    args = [
                        gnn_python,
                        str(SOURCE_DIR / "gnn.py"),
                        "40",
                        "3",
                        str(message_steps),
                        split,
                        name,
                        checkpoint,
                        directory.name,
                    ]
                    args.extend(str(flag) for flag in flags)
                    subprocess.run(
                        args + training_args, cwd=str(workdir), check=True
                    )
                    if split in scores[label]:
                        path = (
                            workdir
                            / "dir"
                            / checkpoint
                            / ("evaluation_(%s).npy" % split)
                        )
                        with path.open("rb") as stream:
                            np.load(stream)  # Advance past per-sample MSEs.
                            targets = np.load(stream)
                            predictions = np.load(stream)
                        # The saved targets retain a singleton frame axis.
                        scores[label][split].append(
                            np.square(targets[:, 0] - predictions).mean()
                        )
            # The saved summary lists three checkpoints for each phase:
            # fitting, training-set evaluation, validation, and testing.
            model_results[experiment_id] = {
                "checkpoint_folder_list": checkpoints * 4,
                "n_initial_steps_list": [100] * 3 + [None] * 9,
            }

        with (workdir / ("data_2d_%d" % model_number)).open("wb") as stream:
            pickle.dump(model_results, stream)

        axis = axes[model_number - 1]
        for label, table_label, color in (
            ("ML model", "ML", "b"),
            ("HML model", "HML", "r"),
            ("HML model (with HF inputs)", "HF target reconstruction", None),
        ):
            valid, test = scores[label]["valid"], scores[label]["test"]
            result_rows[(str(model_number), table_label)] = [
                "%.2f / %.2f" % (v * 1000, t * 1000)
                for v, t in zip(valid, test)
            ]
            if color:
                axis.plot(
                    TRAINING_SAMPLES,
                    valid,
                    color + "o-",
                    lw=2,
                    label="Validation (%s)" % table_label,
                )
                axis.plot(
                    TRAINING_SAMPLES,
                    test,
                    color + "o--",
                    lw=2,
                    label="Testing (%s)" % table_label,
                )
        axis.set(
            xlabel="#Training samples",
            ylabel="MSE",
            title="(2D model %d)" % model_number,
        )
        axis.set_xticks(TRAINING_SAMPLES)
        axis.set_ylim(0, 13e-4)
        axis.ticklabel_format(useOffset=False)
    axes[-1].legend(bbox_to_anchor=(1.62, 1))
    figure.tight_layout()
    figure.subplots_adjust(wspace=0.34, hspace=0.25)
    figure.savefig(str(workdir / "2d.pdf"), dpi=500)
    plt.close(figure)

    table = pd.DataFrame.from_dict(
        result_rows, orient="index", columns=TRAINING_SAMPLES
    )
    table.index = pd.MultiIndex.from_tuples(
        table.index, names=["Model", "Surrogate technique"]
    )
    table.columns = pd.MultiIndex.from_product(
        [["#Training samples"], [str(count) for count in TRAINING_SAMPLES]]
    )
    (workdir / "2d.tex").write_text(table.to_latex(), encoding="utf-8")
    return table


def _train_3d(
    inputs, targets, epochs, test_size, denominator, rate, activation
):
    """Fit one 3D surrogate and return loss histories and test-set PMSE."""
    seed = 43
    x_rest, x_test, y_rest, y_test = train_test_split(
        inputs, targets, test_size=test_size, random_state=seed
    )
    x_train, x_valid, y_train, y_valid = train_test_split(
        x_rest, y_rest, test_size=0.25, random_state=seed
    )
    scaler = StandardScaler().fit(x_train)
    x_train, x_valid, x_test = (
        scaler.transform(part) for part in (x_train, x_valid, x_test)
    )
    # Fit target scalers on training data for each component. Each scaler
    # standardizes the element-nodal locations independently.
    for j in range(targets.shape[-1]):
        scaler = StandardScaler().fit(y_train[:, :, j])
        for part in (y_train, y_valid, y_test):
            part[:, :, j] = scaler.transform(part[:, :, j])

    np.random.seed(seed)
    model = models.Sequential()
    output_size = y_train.shape[1] * y_train.shape[2]
    for _ in range(4):
        model.add(layers.BatchNormalization())
        model.add(
            layers.Dense(output_size // denominator, activation=activation)
        )
    model.add(layers.Dense(output_size))
    model.compile(
        loss="mean_squared_error",
        optimizer=optimizers.Adam(rate),
    )
    history = model.fit(
        x_train,
        y_train.reshape(-1, output_size),
        epochs=epochs,
        validation_data=(x_valid, y_valid.reshape(-1, output_size)),
        callbacks=[
            callbacks.EarlyStopping(patience=100, restore_best_weights=True)
        ],
        verbose=0,
    ).history
    prediction = model.predict(x_test, verbose=0).reshape(y_test.shape)
    # Average over test loads first, then over components at each location.
    point_errors = np.square(y_test - prediction).mean(axis=0)
    return {
        "loss": history["loss"],
        "val_loss": history["val_loss"],
        "pmse": point_errors.mean(axis=1)[None, :],
    }


def _run_3d(workdir):
    """Compare load-based and LF-displacement surrogates for the 3D model."""
    parameters = np.loadtxt(
        str(workdir / "input_3d.csv"), delimiter=",", dtype=np.float32, ndmin=2
    )
    targets = np.loadtxt(
        str(workdir / "output_3d_highfidelity.csv"),
        delimiter=",",
        dtype=np.float32,
    )
    lf = np.loadtxt(
        str(workdir / "output_3d_lowfidelity.csv"),
        delimiter=",",
        dtype=np.float32,
    )
    # The Abaqus sweeps share the same 100 loads. Output CSV rows are
    # grouped by load; high-fidelity rows contain stress and strain.
    count = 100
    if parameters.shape[0] != count:
        raise ValueError("input_3d.csv must contain one row per load (100)")
    for field in (targets, lf):
        if field.ndim != 2 or not field.size or field.shape[0] % count:
            raise ValueError("Expected complete response rows for 100 loads")
    inputs = {
        "ML": parameters.reshape(count, -1),
        "HML": lf.reshape(count, -1),
    }
    targets = targets.reshape(count, -1, targets.shape[-1])

    figure, axes = plt.subplots(2, 2, figsize=(15, 13))
    results = []
    configurations = (
        (100, 0.96, 100, 1e-4, "relu"),
        (100, 0.96, 100, 1e-4, "elu"),
        (1000, 0.96, 1000, 1e-3, "relu"),
        (1000, 0.80, 100, 1e-4, "relu"),
    )
    for i, (axis, configuration) in enumerate(
        zip(axes.flat, configurations), start=1
    ):
        print("Training 3D model %d" % i, flush=True)
        # Both surrogate types use the same targets and deterministic split.
        result = {
            name: _train_3d(values, targets, *configuration)
            for name, values in inputs.items()
        }
        results.append(result)
        for name, style in (("ML", "--"), ("HML", "-")):
            axis.plot(
                result[name]["loss"],
                "r" + style,
                lw=2,
                label="Training (%s)" % name,
            )
            axis.plot(
                result[name]["val_loss"],
                "b" + style,
                lw=2,
                label="Validation (%s)" % name,
            )
        axis.set(
            xlabel="epoch",
            ylabel="loss",
            yscale="log",
            title="(3D model %d)" % i,
        )

    axes[0, 1].legend(bbox_to_anchor=(1.05, 1))
    figure.tight_layout()
    figure.subplots_adjust(wspace=0.25, hspace=0.25)
    figure.savefig(str(workdir / "3d.pdf"), dpi=500)
    plt.close(figure)
    with (workdir / "data_3d").open("wb") as stream:
        pickle.dump(results, stream)
    table = pd.DataFrame(
        {
            "3D model %d" % i: [
                result["ML"]["loss"][-1],
                result["HML"]["loss"][-1],
                result["ML"]["val_loss"][-1],
                result["HML"]["val_loss"][-1],
            ]
            for i, result in enumerate(results, start=1)
        },
        index=[
            "Training (ML)",
            "Training (HML)",
            "Validation (ML)",
            "Validation (HML)",
        ],
    )
    (workdir / "3d.tex").write_text(
        table.to_latex(float_format="%.7f"), encoding="utf-8"
    )
    return results


def _write_contours(workdir, abaqus, results):
    """Render the eight PMSE fields on a temporary copy of the Abaqus ODB."""
    with tempfile.TemporaryDirectory(
        prefix="hml_contours_", dir=str(workdir)
    ) as directory:
        directory = Path(directory)
        odb_path = directory / "Job-1.odb"
        # Write PMSE fields to a copy to preserve the solver's ODB.
        copyfile(str(workdir / odb_path.name), str(odb_path))
        paths = []
        for i, result in enumerate(results, start=1):
            for name in ("ML", "HML"):
                path = directory / ("pmse_%d_%s" % (i, name))
                np.savetxt(
                    str(path) + ".csv",
                    result[name]["pmse"].reshape(-1, 1),
                    delimiter=",",
                )
                paths.append(str(path))
        _run_abaqus(
            abaqus, workdir, "render_pmse_contours.py", str(odb_path), *paths
        )

        figure, axes = plt.subplots(
            len(results), 2, figsize=(20, 23), squeeze=False
        )
        for i, (axis, path) in enumerate(zip(axes.flat, paths)):
            # Keep the viewport margins so the Abaqus legend stays visible.
            image = plt.imread(path + ".png")
            axis.imshow(image)
            axis.set_xticks([])
            axis.set_yticks([])
            if i < 2:
                axis.set_title(("ML", "HML")[i])
            if i % 2 == 0:
                axis.set_ylabel("3D model %d" % (i // 2 + 1))
        figure.subplots_adjust(wspace=0.1, hspace=0.03)
        figure.savefig(str(workdir / "visualization_3d.png"), dpi=300)
        plt.close(figure)


def run_workflow(
    workdir, gnn_python, abaqus, generate_datasets, contours, evaluate_2d=False
):
    """Run the requested simulation stages and return the model results."""
    if generate_datasets:
        for script, mode in (
            ("2d.py", "id"),
            ("2d.py", "ood"),
            ("3d.py", "lf"),
            ("3d.py", "hf"),
        ):
            print("Generating %s %s data" % (script, mode), flush=True)
            _run_abaqus(abaqus, workdir, script, mode)

    if contours and not (workdir / "Job-1.odb").is_file():
        raise FileNotFoundError(
            "Job-1.odb is required for contours. Generate the Abaqus datasets "
            "or disable contours."
        )
    with plt.rc_context(
        {
            "font.size": 14,
            "axes.titlesize": 17,
            "axes.labelsize": 17,
            "xtick.labelsize": 14,
            "ytick.labelsize": 14,
            "legend.fontsize": 14,
            "figure.titlesize": 20,
        }
    ):
        _write_runtime_results(workdir)
        results_2d = _run_2d(workdir, gnn_python, evaluate_2d)
        results_3d = _run_3d(workdir)
        if contours:
            _write_contours(workdir, abaqus, results_3d)
    return {"2d": results_2d, "3d": results_3d}
