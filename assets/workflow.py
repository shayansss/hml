"""Create a diagram of the HML workflow for the README file."""

from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
from matplotlib import rcParams
from matplotlib.patches import FancyArrowPatch, FancyBboxPatch


OUTPUT = Path(__file__).with_name('workflow.png')

INK = '#17283b'
GREY = '#536477'
PALE = '#dae2e9'
BLUE = '#286f9b'
TEAL = '#087f79'
ORANGE = '#b46b35'

rcParams.update(
    {
        'font.family': 'DejaVu Sans',
        'mathtext.fontset': 'dejavusans',
        'figure.facecolor': 'white',
        'savefig.facecolor': 'white',
    }
)


def add_arrow(ax, start, end, color=GREY, linestyle='-', linewidth=1.5):
    ax.add_patch(
        FancyArrowPatch(
            start,
            end,
            arrowstyle='-|>',
            mutation_scale=12,
            color=color,
            linewidth=linewidth,
            linestyle=linestyle,
            shrinkA=0,
            shrinkB=0,
        )
    )


def add_box(ax, x, y, width, height, edge, fill):
    ax.add_patch(
        FancyBboxPatch(
            (x, y),
            width,
            height,
            boxstyle='round,pad=0.035,rounding_size=0.09',
            facecolor=fill,
            edgecolor=edge,
            linewidth=1.15,
        )
    )


def main():
    fig = plt.figure(figsize=(12, 3.8))
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set(xlim=(0, 12), ylim=(0, 3.8))
    ax.axis('off')

    ax.text(0.42, 3.38, 'HML', fontsize=33, weight='bold', color=INK, va='center')
    ax.text(
        2.0,
        3.38,
        'Multi-fidelity surrogates for soft-tissue mechanics',
        fontsize=16,
        weight='bold',
        color=INK,
        va='center',
    )
    ax.plot([0.42, 11.58], [2.88, 2.88], color=PALE, linewidth=1)

    ax.text(0.46, 2.28, 'Physical inputs', fontsize=11.5, weight='bold', color=INK)
    ax.text(0.46, 1.94, 'Geometry · loads', fontsize=10, color=GREY)
    ax.text(0.46, 1.66, 'Material properties', fontsize=10, color=GREY)
    add_arrow(ax, (2.02, 1.90), (2.47, 1.90))

    add_box(ax, 2.54, 1.25, 2.04, 1.31, '#afc9d8', '#f4f8fa')
    ax.text(
        3.56,
        2.30,
        'Low-fidelity FEM',
        ha='center',
        fontsize=11.7,
        weight='bold',
        color=BLUE,
    )

    xs = np.linspace(2.89, 4.23, 5)
    ys = np.linspace(1.48, 2.08, 3)
    for y in ys:
        ax.plot(xs, [y] * len(xs), color=BLUE, linewidth=0.75, alpha=0.85)
    for x in xs:
        ax.plot([x] * len(ys), ys, color=BLUE, linewidth=0.75, alpha=0.85)
    for row in range(2):
        for column in range(4):
            ax.plot(
                xs[column : column + 2],
                ys[row : row + 2],
                color=BLUE,
                linewidth=0.75,
                alpha=0.85,
            )

    add_arrow(ax, (4.66, 1.90), (5.27, 1.90))
    ax.text(4.96, 2.11, r'$\mathbf{y}_{LF}$', ha='center', color=BLUE, fontsize=12)

    add_box(ax, 5.35, 1.25, 3.03, 1.31, '#9ccbc5', '#f2f9f8')
    ax.text(
        6.865,
        2.30,
        'Graph neural network',
        ha='center',
        fontsize=11.7,
        weight='bold',
        color=TEAL,
    )

    for x, label in [(5.87, 'Encode'), (6.865, 'Process'), (7.86, 'Decode')]:
        ax.text(x, 1.43, label, ha='center', fontsize=8.5, color=GREY)
        points = np.array(
            [[-0.20, 0.04], [0, 0.24], [0.20, 0.04], [0, -0.17]]
        ) + [x, 1.86]
        for start, end in [(0, 1), (1, 2), (2, 3), (3, 0), (0, 2), (1, 3)]:
            ax.plot(
                *points[[start, end]].T,
                color='#6eaaa5',
                linewidth=0.8,
            )
        ax.scatter(
            *points.T,
            s=17,
            c=TEAL,
            edgecolors='white',
            linewidths=0.5,
            zorder=3,
        )

    add_arrow(ax, (6.17, 1.88), (6.52, 1.88), TEAL, linewidth=1)
    add_arrow(ax, (7.17, 1.88), (7.52, 1.88), TEAL, linewidth=1)
    add_arrow(ax, (8.46, 1.9), (9.05, 1.9), TEAL)
    ax.text(
        8.76,
        2.11,
        r'$\hat{\mathbf{y}}_{HF}$',
        ha='center',
        color=TEAL,
        fontsize=12,
    )
    ax.text(9.15, 2.27, 'Predicted response', fontsize=11.5, weight='bold', color=INK)
    ax.text(9.15, 1.95, 'Displacement + stress', fontsize=10, color=GREY)
    ax.text(
        9.15,
        1.66,
        r'$\hat{\mathbf{y}}_{HF}=g_\theta(\mathbf{y}_{LF},\,G)$',
        fontsize=12.3,
        color=TEAL,
    )

    ax.plot([0.42, 11.58], [0.99, 0.99], color=PALE, linewidth=0.8)
    ax.text(0.46, 0.52, 'TRAINING ONLY', fontsize=9, weight='bold', color=ORANGE, va='center')
    ax.text(
        2.54,
        0.52,
        'High-fidelity FEM reference',
        fontsize=10.5,
        color=INK,
        va='center',
    )
    add_arrow(ax, (4.94, 0.52), (5.52, 0.52), ORANGE, '--')
    ax.text(
        5.68,
        0.52,
        r'$\min_\theta\ \mathcal{L}(\hat{\mathbf{y}}_{HF},\mathbf{y}_{HF})$',
        fontsize=12,
        color=ORANGE,
        va='center',
    )

    fig.savefig(OUTPUT, dpi=220, facecolor='white')
    plt.close(fig)


if __name__ == '__main__':
    main()
