# HML: Hybrid machine learning
This repository contains the research code of our publication, entitled "[Multi-fidelity surrogate modeling through hybrid machine learning for biomechanical and finite element analysis of soft tissues](https://shayansss.github.io/files/2022_09.pdf)".

Surrogates are typically used to speed up numerical simulations, based on the generated numerical results gathered inside some datasets by an expensive numerical solver to then train a machine learning model that can be used instead of the slow numerical model. Our hybrid machine learning (HML) algorithm utilized a similar method; However, it firstly has a reduced-order (but fast enough) numerical submodel that can give a rough estimate of the results, and secondly a machine learning submodel within this hybrid implementation improves the accuracy of the low-fidelity results to the level of the high-fidelity results. The main benefits of it, which is potentially applicable in many of the soft tissues' finite element simulations, are its non-destructive and efficient implementation (since it does not complicate learning and can work with limited data of multi-physics problems). Here, we performed some empirical tests, as elaborated in the paper.

## Citation
If this research data is useful for your work, kindly please consider citing our work ([DOI](https://doi.org/10.1016/j.compbiomed.2022.105699) | [PDF](https://shayansss.github.io/files/2022_06.pdf)):

```
@article{sajjadinia2022,
title = {Multi-fidelity surrogate modeling through hybrid machine learning for biomechanical and finite element analysis of soft tissues},
journal = {Computers in Biology and Medicine},
volume = {148},
pages = {105699},
year = {2022},
issn = {0010-4825},
doi = {10.1016/j.compbiomed.2022.105699},
author = {Seyed Shayan Sajjadinia and Bruno Carpentieri and Duraisamy Shriram and Gerhard A. Holzapfel},
}
```

## Dependency
For machine learning implementation:
- Python = 3.6.13
- tensorflow-gpu >= 1.15, < 2
- dm-sonnet < 2
- numpy
- matplotlib
- pandas
- scikit-learn

For generation of datasets and contour plots:
- Visual Studio = 2019 (at least the Community edition)
- Intel® Parallel Studio XE = 2020 with Update 4
- Abaqus/CAE = 2021 (full version)

## Installation
You should install all the dependencies (tested successfully on Windows 10). For a simple installation of the Python libraries and relevant tools, use [(Ana)conda](https://www.anaconda.com/). For the numerical implementation, install the other software packages before the Abaqus installation, which can be tricky, as they should be linked properly (for the Fortran subroutine implementation). This is described (using some other similar versions) in [this tutorial](http://dx.doi.org/10.13140/RG.2.2.33539.32800). You can download the archive by

    git clone https://github.com/shayansss/hml

## Dataset generation
In the root directory, create the datasets automatically by the numerical solver using these commands:

    abaqus cae noGui=2d.py -- id
    abaqus cae noGui=2d.py -- ood
    abaqus cae noGui=3d.py -- lf
    abaqus cae noGui=3d.py -- hf

 Note that depending on your system, it may take between minutes to hours to have them all.

## Experiment workflow

Run the full workflow from the repository root.

```text
python run_experiments.py --generate-datasets
```

Omit `--generate-datasets` to reuse existing CSV datasets and Abaqus output. The working directory defaults to the repository root. Set `--workdir` to keep numerical data, checkpoints, and reports in a different directory. Run `python run_experiments.py --help` for the available options.

Use `--evaluate-2d` to reuse trained graph checkpoints for the 2D evaluations. By default, the workflow trains fresh checkpoints.

For existing 2D data generated with a shared HF/LF material state, regenerate both 2D datasets and train fresh checkpoints before comparing prediction errors.

The same workflow is available as a Python function.

```python
from run_experiments import generate_paper_results

results = generate_paper_results(generate_datasets=True)
```

If the 2D graph model uses a separate environment, point `--gnn-python` to its Python executable with TensorFlow 1 and Sonnet 1. Abaqus must be available on PATH for dataset generation and contour plots, or supplied with `--abaqus`. When running with existing CSVs and without Abaqus, use `--no-contours`.

The workflow saves `comparison.pdf`, `2d.pdf`, `3d.pdf`, their LaTeX tables, and the experiment metrics. With contours enabled, it renders `visualization_3d.png` and its legend directly from the high-fidelity `Job-1.odb`.

The 2D plot compares ML and HML predictions. The additional HF target reconstruction row in `2d.tex` reproduces the paper's supplementary experiment in which the GNN receives the same HF response it is scored against. Its MSE measures reconstruction.

## Evaluation and expected results

We ran tests for different simulations, hyperparameters, etc., and the results are illustrated and compared. These results demonstrate that the hybrid versions outperform their machine learning counterparts. Some metrics are selected to approximate the errors, in particular, the *pointwise mean square error* described in our [previous work](https://shayansss.github.io/files/2021_11.pdf).

## Experiment customization
The experiment hyperparameters are defined in `experiment_workflow.py`. The numerical models and physics problems can be changed using the options available in Abaqus. You can increase the fidelity of the constitutive equations by the `NONLIPLS.for` and `*.cae` files, although it may increase the computational costs extremely, covered in our previous studies of the [bone-cartilage modeling](https://shayansss.github.io/files/2019_09_preprint.pdf) and [pre-stress modeling](https://shayansss.github.io/files/2021_02.pdf). This procedure is straightforward, but regardless of any surrogate you implement using Abaqus, some knowledge of the Abaqus scripting is needed.

## FAQ

**Does this method outperform physics-informed machine learning methods?**

We compared HML with purely data-driven ML surrogates. A comparison with physics-informed methods would require evaluating accuracy, training cost, and inference cost under comparable conditions.

**Why do I obtain different results?**

Random initialization, data shuffling, and differences in software or hardware can affect error values. Following the study's modelling and training procedure in a comparable environment should produce similar trends.

**Can I use this code in my biomechanical research?**

Yes. Adapt the geometry, material models, boundary conditions, and surrogate training to your application and assess its accuracy. The code assumes familiarity with finite element modelling and machine learning.

**How does HML use the low-fidelity model?**

The network trains on paired LF responses and HF targets for the same physical cases. Each new prediction requires an LF solve followed by neural network evaluation. The LF model should capture useful response patterns at a lower computational cost.

**Can I run an example without commercial solver?**

Yes. The 2D Python example uses scikit-fem and compares LF, ML, and HML on a strain-stiffening slab. It prints raw MSE and relative displacement and stress errors for three training seeds. Its docstring includes environment setup, and comments record measured reference results. Run `python open_fem_comparison.py`. For an introductory surrogate modelling tutorial, see our PMSE project. [View the script](open_fem_comparison.py) or [visit PMSE](https://github.com/shayansss/pmse).

**Which studies extend related multi-fidelity surrogates in the next few years?**

Later studies address limited HF data through physical data augmentation, learning across mesh resolutions, reduced-order representations, and uncertainty-aware operator learning.

- **EHML — Sajjadinia et al. (2024).** Our Extended Hybrid Machine Learning framework combines physics-constrained data augmentation, graph learning, and autoencoder feature compression for knee cartilage modelling across physical fidelities and scales. The study investigates learning from few examples and transfer to larger-scale simulations. [Paper](https://doi.org/10.1109/ACCESS.2024.3416872) and [implementation](https://github.com/shayansss/ehml).

- **Multifidelity graph neural networks — Taghizadeh et al. (2025, first published online in 2024).** This work combines LF and HF data in graph surrogates for mesh-based PDE simulations, targeting improved accuracy with lower training cost. It is closely related to learning from finite element meshes. [Paper](https://doi.org/10.1111/mice.13312).

- **Multifidelity deep learning modelling of spatiotemporal lung mechanics (2025).** This study combines coarse- and fine-mesh lung simulations with dimensionality reduction and a multi-fidelity neural network to predict displacement and alveolar pressure fields. It illustrates the approach in another soft-tissue application. [Paper](https://pmc.ncbi.nlm.nih.gov/articles/PMC12504473/).

- **A multi-fidelity Bayesian neural operator for mechanics of spinodal metamaterial — You et al. (2026).** This work combines LF finite element simulations with sparse HF experimental data. Bayesian operator learning, residual correction, and active sampling address prediction uncertainty and data acquisition. [Paper](https://doi.org/10.1038/s41524-026-02112-y).

## Other contributions
I would like to thank everyone who contributed to this project, including the co-authors of the paper, anonymous reviewers, and others who provide useful feedback. Special thanks go to [Prof. Duraisamy Shriram](https://scholar.google.com/citations?user=HtBrxbsAAAAJ&hl=en) for his help in the implementation of the numerical 3D model.

## Last update

We improved the code formatting and documentation and corrected minor issues in the data flow. An implementation that follows the study’s modelling and training procedure in a comparable Abaqus environment should produce similar results. Exact error values can vary across runs because of random initialization and training-data shuffling.

Reproducing the original simulations exactly is challenging, even for me. I created a simpler, open-source 2D Python example to show how a low-fidelity simulation can improve prediction accuracy when high-fidelity training data are scarce. [Run the 2D comparison](open_fem_comparison.py).
