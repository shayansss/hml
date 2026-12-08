"""Generate datasets, train surrogates, and produce reports for the paper."""

import argparse
import sys
from importlib import import_module
from pathlib import Path

SOURCE_DIR = Path(__file__).resolve().parent


def generate_paper_results(
    workdir=SOURCE_DIR,
    *,
    gnn_python=None,
    abaqus="abaqus",
    generate_datasets=False,
    contours=True,
    evaluate_2d=False,
):
    """Run the paper's 2D and 3D experiments and save their reports.

    The workdir directory holds input datasets, checkpoints, and reports.
    The gnn_python executable defaults to the current interpreter and must
    provide TensorFlow 1 and Sonnet 1. The abaqus executable is used when
    generate_datasets or contours is enabled.

    Set generate_datasets to rerun the Abaqus sweeps and replace their data.
    Set contours to False to skip contour rendering. Rendering requires
    Job-1.odb in workdir. Set evaluate_2d to reuse the existing GNN
    checkpoints. The default fits new checkpoints for every configuration.

    Return a dictionary with the 2D MSE table under "2d" and the four 3D
    configurations' loss histories and PMSE arrays under "3d".
    """
    workdir = Path(workdir).resolve()
    workdir.mkdir(parents=True, exist_ok=True)
    gnn_python = str(gnn_python or sys.executable)

    # Keep module import and CLI help independent of the experiment stack.
    workflow = import_module("experiment_workflow")
    return workflow.run_workflow(
        workdir,
        gnn_python,
        str(abaqus),
        generate_datasets,
        contours,
        evaluate_2d,
    )


def main():
    """Parse command-line options and run the reproduction workflow."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--workdir",
        type=Path,
        default=SOURCE_DIR,
        help="Directory for datasets, checkpoints, and reports",
    )
    parser.add_argument(
        "--gnn-python", help="Python executable with TensorFlow 1 and Sonnet 1"
    )
    parser.add_argument(
        "--abaqus", default="abaqus", help="Abaqus launcher executable"
    )
    parser.add_argument(
        "--generate-datasets",
        action="store_true",
        help="Run the Abaqus dataset generators",
    )
    parser.add_argument(
        "--evaluate-2d",
        action="store_true",
        help="Evaluate existing 2D checkpoints and skip their training",
    )
    parser.add_argument(
        "--no-contours",
        dest="contours",
        action="store_false",
        help="Skip the Abaqus PMSE contour figure",
    )
    generate_paper_results(**vars(parser.parse_args()))


if __name__ == "__main__":
    main()
