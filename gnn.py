"""Train and evaluate the 2D MeshGraphNets surrogates."""

import argparse
import os
from shutil import rmtree

import numpy as np
import sonnet as snt
import tensorflow.compat.v1 as tf

# Configure TensorFlow before importing the graph modules.
tf.enable_resource_variables()
tf.disable_eager_execution()

from meshgraphnets import common, core_model, dataset, normalization  # noqa: E402


class Model(snt.AbstractModule):
    """Build a 2D surrogate based on the original MeshGraphNets model.

    The graph uses only edges in world space because there is no contact.
    The input_hf and input_mat flags select the use of high-fidelity results
    and material parameters. The name determines whether the model is hybrid.
    """

    def __init__(
        self,
        output_size=6,
        latent_size=40,
        num_layers=3,
        message_passing_steps=3,
        edge_normalizer_size=3,
        input_hf=False,
        input_nodal_disp=False,
        input_fixed_nodes=False,
        input_mat=False,
        name='hml',
    ):
        """Configure graph features, normalizers, and network width."""
        super(Model, self).__init__(name=name)

        learned_model = core_model.EncodeProcessDecode(
            output_size, latent_size, num_layers, message_passing_steps
        )

        node_normalizer_size = 0

        self._hybrid = name.startswith('hml')
        if self._hybrid:
            node_normalizer_size = 6
        else:
            input_nodal_disp = input_fixed_nodes = input_mat = True

        if input_nodal_disp:
            node_normalizer_size += 2

        if input_fixed_nodes:
            node_normalizer_size += 2

        if input_mat:
            node_normalizer_size += 1

        with self._enter_variable_scope():  # for Sonnet
            self._learned_model = learned_model
            self._output_normalizer = normalization.Normalizer(
                size=output_size, name='output_normalizer'
            )
            self._node_normalizer = normalization.Normalizer(
                size=node_normalizer_size, name='node_normalizer'
            )
            self._edge_normalizer = normalization.Normalizer(
                size=edge_normalizer_size, name='edge_normalizer'
            )
            self.input_hf = input_hf
            self.input_nodal_disp = input_nodal_disp
            self.input_fixed_nodes = input_fixed_nodes
            self.input_mat = input_mat

    def _build_graph(self, inputs, is_training):
        """Build the normalized node and edge features for a mesh frame."""
        node_features = [inputs['mat']] if self.input_mat else []
        if self._hybrid:
            node_features.append(
                inputs['hf_res' if self.input_hf else 'lf_res']
            )
        if self.input_fixed_nodes:
            node_features.append(tf.one_hot(inputs['fixed_nodes'][:, 0], 2))
        if self.input_nodal_disp:
            node_features.append(inputs['nodal_disp'])
        node_features = tf.concat(node_features, axis=-1)

        senders, receivers = common.triangles_to_edges(inputs['cells'])

        # Encode each directed edge by its world-space offset and length.
        relative_world_pos = tf.gather(
            inputs['world_pos'], senders
        ) - tf.gather(inputs['world_pos'], receivers)

        edge_features = tf.concat(
            [
                relative_world_pos,
                tf.norm(relative_world_pos, axis=-1, keepdims=True),
            ],
            axis=-1,
        )

        mesh_edges = core_model.EdgeSet(
            name='mesh_edges',
            features=self._edge_normalizer(edge_features, is_training),
            receivers=receivers,
            senders=senders,
        )

        return core_model.MultiGraph(
            node_features=self._node_normalizer(node_features, is_training),
            edge_sets=[mesh_edges],
        )

    def _build(self, inputs):
        """Predict responses in original units using training statistics."""
        graph = self._build_graph(inputs, is_training=False)
        per_node_network_output = self._learned_model(graph)
        return self._output_normalizer.inverse(per_node_network_output)

    @snt.reuse_variables
    def loss(self, inputs):
        """Average the sum of squared normalized response errors per node."""
        graph = self._build_graph(inputs, is_training=True)
        network_output = self._learned_model(graph)
        target_position = inputs["hf_res"]
        target_normalized = self._output_normalizer(target_position)

        error = tf.reduce_sum(
            (target_normalized - network_output) ** 2, axis=1
        )
        loss = tf.reduce_mean(error)
        return loss


def train(
    model,
    dataset_dir,
    checkpoint_dir,
    learning_rate,
    n_initial_steps=400,
    num_training_steps=2001,
    save_checkpoint_secs=30,
    start_afresh=True,
):
    """Train on mesh frames and write checkpoints and loss history.

    The first n_initial_steps update the normalizers and count toward
    num_training_steps. With start_afresh enabled, remove the previous
    checkpoint directory before training. Save losses followed by step
    numbers as two arrays in train.npy.
    """
    # Checkpoint removal uses equality to True for legacy callers.
    if start_afresh == True and os.path.exists(checkpoint_dir):  # noqa: E712
        rmtree(checkpoint_dir)

    ds = dataset.load_dataset(dataset_dir, "train")
    # Split trajectory records into one mesh frame per optimization step.
    ds = ds.flat_map(tf.data.Dataset.from_tensor_slices)
    ds = ds.shuffle(10000, seed=40).repeat(None).prefetch(10)

    inputs = tf.data.make_one_shot_iterator(ds).get_next()
    loss_op = model.loss(inputs)
    global_step = tf.train.create_global_step()
    lr = (
        tf.train.exponential_decay(
            learning_rate=learning_rate,
            global_step=global_step,
            decay_steps=int(5e6),
            decay_rate=0.1,
        )
        + 1e-8
    )
    optimizer = tf.train.AdamOptimizer(learning_rate=lr)
    train_op = optimizer.minimize(loss_op, global_step=global_step)
    with tf.control_dependencies([train_op]):
        training_step = tf.identity(global_step)
    # Accumulate normalization statistics without running the optimizer.
    with tf.control_dependencies([loss_op]):
        warmup_step = tf.assign_add(global_step, 1)

    with tf.train.MonitoredTrainingSession(
        checkpoint_dir=checkpoint_dir,
        save_checkpoint_secs=save_checkpoint_secs,
    ) as sess:
        loss_list = []
        step_list = []
        step = sess.run(global_step)
        while step < num_training_steps and not sess.should_stop():
            next_step = (
                warmup_step if step < n_initial_steps else training_step
            )
            step, loss = sess.run([next_step, loss_op])
            if step % 100 == 0:
                print('Step %s: Loss %s\n' % (step, loss))
            loss_list.append(loss)
            step_list.append(step)
        print('Training complete.')

    fdir = os.path.join(checkpoint_dir, 'train.npy')
    with open(fdir, 'wb') as f:
        np.save(f, np.array(loss_list))
        np.save(f, np.array(step_list))


def eval(model, dataset_dir, checkpoint_dir, db_key="test"):
    """Evaluate each mesh record using a prediction from its first frame.

    Save the per-record MSE, targets, and predictions as consecutive arrays
    in evaluation_(split).npy. Only the targets retain the record frame axis.
    """
    if tf.train.latest_checkpoint(checkpoint_dir) is None:
        raise ValueError('No trained checkpoint in %s' % checkpoint_dir)
    ds = dataset.load_dataset(dataset_dir, db_key)

    inputs = tf.data.make_one_shot_iterator(ds).get_next()

    def evaluate(model, inputs):
        """Predict from the first mesh frame and score the saved targets."""
        target = inputs['hf_res']
        initial_state = {k: v[0] for k, v in inputs.items()}
        prediction = model(initial_state)
        error = tf.reduce_mean((prediction - target) ** 2)
        return [error, target, prediction]

    ops = evaluate(model, inputs)
    tf.train.create_global_step()
    with tf.train.MonitoredTrainingSession(
        checkpoint_dir=checkpoint_dir,
        save_checkpoint_secs=None,
        save_checkpoint_steps=None,
    ) as sess:
        error_list = []
        target_list = []
        prediction_list = []

        while not sess.should_stop():
            error, target, prediction = sess.run(ops)
            error_list.append(error)
            target_list.append(target)
            prediction_list.append(prediction)

    print('Error List: %s' % (error_list))

    fdir = os.path.join(checkpoint_dir, 'evaluation_(%s).npy' % (db_key))
    with open(fdir, 'wb') as f:
        np.save(f, np.array(error_list))
        np.save(f, np.array(target_list))
        np.save(f, np.array(prediction_list))


def _parse_bool(value):
    """Parse an explicit True or False string from the command line."""
    if value.lower() in ('true', 'false'):
        return value.lower() == 'true'
    raise argparse.ArgumentTypeError('expected True or False')


def main(argv=None):
    """Select training or evaluation from the positional CLI arguments."""
    parser = argparse.ArgumentParser(
        description='Train or evaluate a 2D surrogate.'
    )
    parser.add_argument('latent_size', type=int)
    parser.add_argument('num_layers', type=int)
    parser.add_argument('message_passing_steps', type=int)
    parser.add_argument('db_key', choices=('train', 'valid', 'test'))
    parser.add_argument('name')
    parser.add_argument('checkpoint')
    parser.add_argument('dataset')
    parser.add_argument('input_hf', type=_parse_bool)
    parser.add_argument('input_nodal_disp', type=_parse_bool)
    parser.add_argument('input_fixed_nodes', type=_parse_bool)
    parser.add_argument('input_mat', type=_parse_bool)
    parser.add_argument('n_initial_steps', type=int, nargs='?')
    parser.add_argument('num_training_steps', type=int, nargs='?')
    parser.add_argument('learning_rate', type=float, nargs='?')
    args = parser.parse_args(argv)
    training = (
        args.n_initial_steps,
        args.num_training_steps,
        args.learning_rate,
    )
    if any(value is not None for value in training) and None in training:
        parser.error(
            'provide n_initial_steps, num_training_steps, and '
            'learning_rate together'
        )

    model = Model(
        latent_size=args.latent_size,
        num_layers=args.num_layers,
        message_passing_steps=args.message_passing_steps,
        name=args.name,
        input_hf=args.input_hf,
        input_nodal_disp=args.input_nodal_disp,
        input_fixed_nodes=args.input_fixed_nodes,
        input_mat=args.input_mat,
    )
    checkpoint_dir = os.path.join('dir', args.checkpoint)
    dataset_dir = os.path.join('gnn_datasets', args.dataset)
    if args.n_initial_steps is None:
        eval(model, dataset_dir, checkpoint_dir, db_key=args.db_key)
    else:
        train(
            model,
            dataset_dir,
            checkpoint_dir,
            learning_rate=args.learning_rate,
            n_initial_steps=args.n_initial_steps,
            num_training_steps=args.num_training_steps,
        )


if __name__ == '__main__':
    main()
