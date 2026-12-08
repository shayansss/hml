# Lint as: python3
# pylint: disable=g-bad-file-header
# Copyright 2020 DeepMind Technologies Limited. All Rights Reserved.
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or  implied.
# See the License for the specific language governing permissions and
# limitations under the License.
# ============================================================================
"""Commonly used data structures and functions."""

import enum

import tensorflow.compat.v1 as tf


class NodeType(enum.IntEnum):
    """Node labels used by the original MeshGraphNets datasets."""

    NORMAL = 0
    OBSTACLE = 1
    AIRFOIL = 2
    HANDLE = 3
    INFLOW = 4
    OUTFLOW = 5
    WALL_BOUNDARY = 6
    SIZE = 9


def triangles_to_edges(faces):
    """Return unique directed sender and receiver indices for a triangle mesh.

    Each shared or boundary edge contributes one edge in each direction.
    """
    edges = tf.concat(
        [
            faces[:, 0:2],
            faces[:, 1:3],
            tf.stack([faces[:, 2], faces[:, 0]], axis=1),
        ],
        axis=0,
    )
    # Canonicalize the endpoints and pack two int32 indices into one int64
    # so both orientations share the same key during deduplication.
    receivers = tf.reduce_min(edges, axis=1)
    senders = tf.reduce_max(edges, axis=1)
    packed_edges = tf.bitcast(tf.stack([senders, receivers], axis=1), tf.int64)
    unique_edges = tf.bitcast(tf.unique(packed_edges)[0], tf.int32)
    senders, receivers = tf.unstack(unique_edges, axis=1)
    return (
        tf.concat([senders, receivers], axis=0),
        tf.concat([receivers, senders], axis=0),
    )
