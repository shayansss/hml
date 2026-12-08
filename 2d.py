"""Generate paired 2D cartilage simulations with Abaqus/CAE.

Use the id mode for in-domain samples and ood for out-of-domain samples.
Each sample yields a pre-stressed high-fidelity response and a low-fidelity
response. Write flattened CSV fields and their shapes under gnn_datasets.
"""

from __future__ import print_function

import json
import os
import sys
import time
from shutil import copyfile, rmtree

import numpy as np
from abaqus import mdb, openMdb, session
from abaqusConstants import NODAL, OFF

if sys.version_info[0] == 2:
    from __builtin__ import xrange as iter_range
else:
    iter_range = range

part_name, instance_name = 'Part-1', 'Part-1-1'
analysis_type = sys.argv[-1]

if analysis_type == 'ood':
    iteration_number = 10
    job_name, model_name = 'Second', 'Model-2'
else:
    iteration_number = 30
    job_name, model_name = 'First', 'Model-1'


class AbaqusJobTools(object):
    """Run Abaqus jobs and query fields in their output databases."""

    def __init__(
        self,
        job_name,
        part_name,
        instance_name,
        model_name,
        mdb,
        session,
        viewport_name='Viewport: 1',
    ):
        """Bind the Abaqus job, mesh, and viewport to this helper."""
        self.job_name = job_name
        self.odb_name = job_name + '.odb'
        self.part_name = part_name
        self.model_name = model_name
        self.instance_name = instance_name
        self.mdb = mdb
        self.session = session
        self.viewport = self.session.viewports[viewport_name]

    def job_submit(self, job_name):
        """Wait for the named job and return its Abaqus status as text."""
        job = self.mdb.jobs[job_name]
        job.submit(consistencyChecking=OFF)
        job.waitForCompletion()
        return str(job.status)

    def open_odb(self, odb_name, read_only=True):
        """Open an output database, retrying once after a short delay."""
        try:
            return self.session.openOdb(name=odb_name, readOnly=read_only)
        except BaseException:
            time.sleep(5)
            print('open_odb() did not work.')
            return self.session.openOdb(name=odb_name, readOnly=read_only)

    def close_odb(self, odb_name=''):
        """Close the named output database or this job's database."""
        if odb_name == '':
            odb_name = self.odb_name
        try:
            self.session.odbs[odb_name].close()
        except BaseException:
            print('close_odb did not work.')

    def save_and_close_odb(self, odb_obj):
        """Persist edits to the output database and close it."""
        odb_obj.save()
        odb_obj.close()

    def output_values(
        self, odb, step_name='Main', frame_num=-1, parameter_name='SDV3'
    ):
        """Read a named field from the specified output frame."""
        return (
            odb.steps[step_name]
            .frames[frame_num]
            .fieldOutputs[parameter_name]
            .values
        )

    def edit_node_by_offset(self, offset_pars):
        """Subtract offsets supplied as flat node-label, dx, dy triplets."""
        self.mdb.meshEditOptions.setValues(
            enableUndo=True, maxUndoCacheElements=0.5
        )
        part_obj = self.mdb.models[self.model_name].parts[self.part_name]
        node_obj = part_obj.nodes
        num = 0
        for i in offset_pars:
            num += 1
            if num % 3 == 1:
                nodes = i - 1
            elif num % 3 == 2:
                u1 = i
            elif num % 3 == 0:
                u2 = i
                part_obj.editNode(
                    nodes=node_obj[nodes],
                    offset1=-u1,
                    offset2=-u2,
                    projectToGeometry=OFF,
                )

    def extract_coords_values(self, frame_num=-1, step_name='Main', odb=''):
        """Return flat node-label, x, y triplets from the coordinate field."""
        if odb == '':
            odb = self.open_odb(self.odb_name)
        temp = []
        coordinates = self.output_values(odb, step_name, frame_num, 'COORD')
        for s in coordinates:
            temp.append(s.nodeLabel)
            temp.append(s.data[0])
            temp.append(s.data[1])

        return temp

    def integration_points_values(
        self, parameters=['SDV3'], frame_num=-1, step_name='Main', odb=''
    ):
        """Return one flat list of value, element, point triplets per field."""
        if odb == '':
            odb = self.open_odb(self.odb_name)
        temp = []
        for sdv in parameters:
            temp.append([])
            output_values = self.output_values(odb, step_name, frame_num, sdv)
            for output_val in output_values:
                temp[-1].append(output_val.data)
                temp[-1].append(output_val.elementLabel)
                temp[-1].append(output_val.integrationPoint)

        return temp


class PrestressOptimizer(AbaqusJobTools):
    """Prepare equilibrium jobs and manage the pre-stress iteration data."""

    def __init__(
        self,
        job_name,
        part_name,
        instance_name,
        model_name,
        mdb,
        session,
        viewport_name='Viewport: 1',
        step_name='EQ',
    ):
        """Clone the model and configure jobs for the equilibrium steps."""
        super(PrestressOptimizer, self).__init__(
            job_name,
            part_name,
            instance_name,
            model_name,
            mdb,
            session,
            viewport_name,
        )
        self.model_name_without_eq = self.model_name
        self.model_name_temp = self.model_name + 'Temp'
        self.step_name = step_name
        job_name = self.job_name
        self.odb_name = job_name + '-withEQ.odb'
        self.model_name = self.model_name_without_eq + '-withEQ'
        self.job_name_temp = job_name + 'Temp'
        self.job_name = job_name + '-withEQ'
        for i in [self.model_name, self.model_name_temp]:
            self.mdb.Model(name=i, objectToCopy=mdb.models[model_name])
        for i in [self.job_name, self.job_name_temp]:
            self.mdb.Job(name=i, objectToCopy=mdb.jobs[job_name])
        self.mdb.jobs[self.job_name_temp].setValues(model=self.model_name_temp)
        self.mdb.jobs[self.job_name].setValues(model=self.model_name)
        self.steps = self.mdb.models[self.model_name].steps
        self.steps_without_eq = self.mdb.models[
            self.model_name_without_eq
        ].steps
        # Isolate the equilibrium solve from the later displacement step.
        for step_name in self.steps.keys():
            if step_name in ['Initial', 'EQ']:
                continue
            self.steps[step_name].suppress()
            self.steps_without_eq[step_name].suppress()
            self.mdb.models[self.model_name_temp].steps[step_name].suppress()

    def error_approximation(self, new_values):
        """Return the largest absolute coordinate error, ignoring labels."""
        t = 0
        temp = []
        for i in new_values:
            t += 1
            if t % 3 != 1:
                temp.append(i)

        return max(abs(value) for value in temp)

    def nodal_error(self, initial_nodal_coords, new_nodal_coords, zeta):
        """Replace coordinates in the new list with relaxed differences."""
        temp = new_nodal_coords
        for t in iter_range(len(initial_nodal_coords)):
            if ((t + 1) % 3) != 1:
                temp[t] = (
                    new_nodal_coords[t] - initial_nodal_coords[t]
                ) * zeta

        return temp

    def write_state_variables(
        self, updated_sdv, initial_parameters, data_path='DATA.txt'
    ):
        """Write one state-variable row per element and integration point."""
        values_per_field = len(updated_sdv[0])
        updated_field_count = len(updated_sdv)
        initial_field_count = len(initial_parameters)
        with open(data_path, "w") as f:
            f.write('1\n')  # Select the row-based branch of Fortran SDVINI.
            for j in iter_range(0, values_per_field, 3):
                state_values = []
                for i in iter_range(initial_field_count):
                    state_values.append(initial_parameters[i][j])

                for i in iter_range(updated_field_count):
                    state_values.append(updated_sdv[i][j])

                element_label = updated_sdv[0][j + 1]
                integration_point = updated_sdv[0][j + 2]
                new_line = '%s, %s' % (element_label, integration_point)
                for item in state_values:
                    new_line = new_line + ', %s' % (item)

                f.write('%s\n' % (new_line))
            f.truncate()

    def finish_optimization(self):
        """Resume loading steps and discard the temporary equilibrium job."""
        for step_name in self.steps.keys():
            if step_name in ['Initial', 'EQ']:
                continue

            self.steps[step_name].resume()
            self.steps_without_eq[step_name].resume()

        del self.mdb.jobs[self.job_name_temp]
        del self.mdb.models[self.model_name_temp]
        print('SDV optimization was successful!')


source_dir = os.environ.get('HML_SOURCE_DIR', os.getcwd())
openMdb(pathName=os.path.join(source_dir, 'NEW.cae'))
mdb.jobs[job_name].setValues(
    userSubroutine=os.path.join(source_dir, 'NONLIPLS.for')
)

# NONLIPLS.for defines the initial and updated state-variable numbers.
sdv = ['SDV2', 'SDV3']
new_sdv = ['SDV14', 'SDV13']
initial_parameter_labels = ['SDV4', 'SDV5']


def run_prestress(
    job_name=job_name,
    part_name=part_name,
    instance_name=instance_name,
    model_name=model_name,
    initial_parameter_labels=initial_parameter_labels,
    sdv=sdv,
    new_sdv=new_sdv,
    reference_depth=-1,
    cartilage_type=1,
    zeta=1.0,
    break_point=0,
    error_limit=1e-4,
):
    """Iterate the equilibrium solve until field and node errors converge.

    Update the state variables and reference mesh between solves. Return
    the Abaqus job helper and a callback that resets the Fortran input for
    the low-fidelity run.
    """
    global mdb
    reference_job = AbaqusJobTools(
        job_name, part_name, instance_name, model_name, mdb, session
    )
    optimizer = PrestressOptimizer(
        job_name, part_name, instance_name, model_name, mdb, session
    )
    mdb = optimizer.mdb
    step_name = optimizer.step_name
    odb_name = optimizer.odb_name

    # SDVINI treats a leading zero as a request to derive state from depth.
    # Later iterations replace that record with per-integration-point values.
    initial_data = '0\n%s, %s' % (reference_depth, cartilage_type)

    def reset_data_txt():
        """Select depth-based initialization in Fortran SDVINI."""
        with open('DATA.txt', "w") as f:
            f.write(initial_data)

    reset_data_txt()

    if optimizer.job_submit(reference_job.job_name) != 'COMPLETED':
        raise RuntimeError('Reference equilibrium job did not complete')

    # Use the undeformed coordinates and initial fields as the reference.
    reference_odb = optimizer.open_odb(reference_job.odb_name)
    initial_nodal_coords = optimizer.extract_coords_values(
        0, step_name, reference_odb
    )
    reference_sdv = optimizer.integration_points_values(
        sdv, 0, step_name, reference_odb
    )
    initial_parameters = optimizer.integration_points_values(
        initial_parameter_labels, 0, step_name, reference_odb
    )
    reference_odb.close()
    values_per_field = len(reference_sdv[0])
    state_field_count = len(sdv)
    copyfile(reference_job.odb_name, odb_name)

    iteration_number = 0
    last_offsets = None
    while True:
        if iteration_number > 50:
            raise Exception('ERROR! HIGH ITERATION NUMBER')

        max_error = 0
        status = optimizer.job_submit(optimizer.job_name)
        if status == 'COMPLETED':
            iteration_number += 1
            odb = optimizer.open_odb(odb_name)
            new_nodal_coords = optimizer.extract_coords_values(
                -1, step_name, odb
            )
            displacement_from_initial = optimizer.nodal_error(
                initial_nodal_coords, new_nodal_coords, zeta
            )

            # Compare the updated state at equilibrium with the reference.
            # Keep the initial state for the next relaxed correction.
            initial_sdv = optimizer.integration_points_values(
                sdv, 0, step_name, odb
            )
            updated_sdv = optimizer.integration_points_values(
                new_sdv, -1, step_name, odb
            )
            odb.close()
            # Each record is [value, element label, integration point].
            # Only the value contributes to the convergence error.
            for field_index in (0, 1):
                for offset in iter_range(0, values_per_field, 3):
                    reference = reference_sdv[field_index][offset]
                    difference = abs(
                        updated_sdv[field_index][offset] - reference
                    )
                    point_error = (
                        difference / abs(reference)
                        if reference
                        else difference
                    )
                    if max_error < point_error:
                        max_error = point_error

            max_error_coords = optimizer.error_approximation(
                displacement_from_initial
            )
            print(
                '** SDV ERROR: %s, ITERATION NUMBER: %s, COORD ERROR: %s **'
                % (max_error, iteration_number, max_error_coords)
            )
            if error_limit > max_error and 1e-3 > max_error_coords:
                break

            if zeta < 0.5 and iteration_number - break_point > 5:
                zeta = zeta * 2

            # Correct the two material fields tracked by the iteration.
            for field_index in iter_range(state_field_count):
                for offset in iter_range(0, values_per_field, 3):
                    if field_index < 2:
                        initial_value = initial_sdv[field_index][offset]
                        residual = (
                            updated_sdv[field_index][offset]
                            - reference_sdv[field_index][offset]
                        )
                        updated_sdv[field_index][offset] = (
                            initial_value - zeta * residual
                        )

            # Move the reference mesh opposite the residual displacement.
            optimizer.edit_node_by_offset(displacement_from_initial)
            copyfile('DATA.txt', 'DATAbackup.txt')
            last_offsets = displacement_from_initial
            optimizer.write_state_variables(updated_sdv, initial_parameters)
        else:
            if status != 'ABORTED' or last_offsets is None:
                raise RuntimeError('Equilibrium job ended with ' + status)
            # Restore the last completed mesh and its matching material state.
            zeta = zeta / 2
            if zeta < 0.1:
                raise Exception('ERROR! ZETA < 0.1')

            optimizer.close_odb(odb_name)
            undo = [
                value if i % 3 == 0 else -value
                for i, value in enumerate(last_offsets)
            ]
            optimizer.edit_node_by_offset(undo)
            last_offsets = None
            copyfile('DATAbackup.txt', 'DATA.txt')
            break_point = iteration_number

    optimizer.finish_optimization()
    return optimizer, reset_data_txt


write_path = os.path.join("gnn_datasets", model_name)


def new_address(file_path, version=None):
    """Resolve an output filename within the current dataset directory."""
    return os.path.join(write_path, file_path)


meta_features = {}


def store_files(key, array, shape):
    """Append a flattened sample and record its frame, entity, and channels."""
    if shape[0] == 1:
        frame_type = "static"
    else:
        frame_type = "dynamic"

    meta_features[key] = {
        "type": frame_type,
        "shape": shape,
        "dtype": array.dtype.name,
    }

    with open(new_address(key) + ".csv", "a") as f:
        np.savetxt(f, array.reshape(-1), delimiter=",")


def _extract_node_labels(frame, assembly, node_set_name):
    """Read node labels in the order of the initial coordinate field."""
    node_data = (
        frame.fieldOutputs['COORD']
        .getSubset(region=assembly.nodeSets[node_set_name], position=NODAL)
        .values
    )
    return np.array([value.nodeLabel for value in node_data]).reshape(-1)


def _export_samples():
    """Generate the paired fidelity records and their CSV metadata."""
    # Fixed seeds make the material and boundary inputs reproducible.
    np.random.seed(41 + iteration_number)
    u1_list = np.random.uniform(0.1, -0.1, iteration_number)

    np.random.seed(42 + iteration_number)
    u2_list = np.random.uniform(0.1, -0.1, iteration_number)

    np.random.seed(43 + iteration_number)
    alpha1_list = np.random.uniform(0.005, 0.010, iteration_number)

    np.random.seed(44 + iteration_number)
    time_span_list = np.random.uniform(1.0, 1000.0, iteration_number)

    if os.path.exists(write_path):
        rmtree(write_path)

    os.makedirs(write_path)

    sample_num = 0
    # Generate both fidelities before advancing to the next load sample.
    for u1, u2, alpha1, _time_span in zip(
        u1_list, u2_list, alpha1_list, time_span_list
    ):
        # Both solvers start from the same prescribed mesh for this load.
        sample_name = model_name + '-sample'
        sample = mdb.Model(
            name=sample_name, objectToCopy=mdb.models[model_name]
        )
        mdb.jobs[job_name].setValues(model=sample_name)
        reference_job = AbaqusJobTools(
            job_name, part_name, instance_name, sample_name, mdb, session
        )
        if model_name == 'Model-1':
            nodes = sample.parts[part_name].nodes
            noise = np.random.RandomState(sample_num).rand(len(nodes), 3) / 300
            offsets = []
            for node, row in zip(nodes, noise):
                offsets.extend((node.label, row[1], row[2]))
            reference_job.edit_node_by_offset(offsets)

        material = (0.0, 0.0, alpha1)
        sample.materials['DZ'].userMaterial.setValues(
            mechanicalConstants=material
        )
        for prestress in [True, False]:
            start_time = time.time()

            if prestress:
                mt, reset_data_txt = run_prestress(model_name=sample_name)
                time_csv_name = 'time_hf.csv'
            else:
                # The LF solve starts with the depth-based material state.
                reset_data_txt()
                mt = reference_job
                time_csv_name = 'time_lf.csv'

            model_obj = mt.mdb.models[mt.model_name]
            model_obj.boundaryConditions['disp'].setValues(u1=u1, u2=u2)
            model_obj.materials['DZ'].userMaterial.setValues(
                mechanicalConstants=material
            )
            if mt.job_submit(mt.job_name) != 'COMPLETED':
                raise RuntimeError(
                    'Abaqus job %s did not complete' % mt.job_name
                )
            elapsed = time.time() - start_time

            with open(new_address(time_csv_name), 'a') as f:
                np.savetxt(f, [elapsed], delimiter=",")

            odb = mt.open_odb(mt.odb_name)
            frames = odb.steps['DISP'].frames
            assembly_obj = odb.rootAssembly
            instance_obj = assembly_obj.instances[mt.instance_name.upper()]

            if prestress:
                # Save mesh and boundary inputs once per paired sample.

                node_labels_all = _extract_node_labels(
                    frames[0], assembly_obj, ' ALL NODES'
                )
                num_nodes = node_labels_all.shape[0]

                node_type_fixed = _extract_node_labels(
                    frames[0], assembly_obj, 'FIXED'
                )
                mask = np.isin(node_labels_all, node_type_fixed)
                node_type_fixed = np.where(mask, 1, 0)
                store_files("fixed_nodes", node_type_fixed, [1, num_nodes, 1])

                node_type_disp = _extract_node_labels(
                    frames[0], assembly_obj, 'DISP'
                )
                mask = np.isin(node_labels_all, node_type_disp)
                node_type_disp = np.zeros((node_labels_all.shape[0], 2))
                node_type_disp[mask] = np.array([u1, u2])
                store_files("nodal_disp", node_type_disp, [1, num_nodes, 2])

                mat = np.array(
                    num_nodes * [alpha1], dtype="float32"
                )  # for all nodes
                store_files("mat", mat, [1, num_nodes, 1])

                num_elements = np.array(
                    [element.label for element in instance_obj.elements]
                ).shape[0]
                cells = np.array(
                    [element.connectivity for element in instance_obj.elements]
                )
                store_files("cells", cells, [1, num_elements, 3])

                temp = (
                    frames[-1]
                    .fieldOutputs['U']
                    .getSubset(region=instance_obj, position=NODAL)
                    .values
                )
                hf_deformation = np.array(
                    [step_values.data for step_values in temp], dtype="float32"
                )
                temp = (
                    frames[-1]
                    .fieldOutputs['S']
                    .getSubset(region=instance_obj, position=NODAL)
                    .values
                )
                hf_stress = np.array(
                    [step_values.data for step_values in temp], dtype="float32"
                )
                hf_res = np.concatenate((hf_deformation, hf_stress), axis=-1)
                store_files("hf_res", hf_res, [1, num_nodes, hf_res.shape[-1]])

            else:
                # ODB mesh coordinates describe the prescribed, unloaded mesh.
                coords = {n.label: n.coordinates for n in instance_obj.nodes}
                world_pos = np.array(
                    [coords[label][:2] for label in node_labels_all],
                    dtype="float32",
                )
                store_files("world_pos", world_pos, [1, num_nodes, 2])
                temp = (
                    frames[-1]
                    .fieldOutputs['U']
                    .getSubset(region=instance_obj, position=NODAL)
                    .values
                )
                lf_deformation = np.array(
                    [step_values.data for step_values in temp], dtype="float32"
                )
                temp = (
                    frames[-1]
                    .fieldOutputs['S']
                    .getSubset(region=instance_obj, position=NODAL)
                    .values
                )
                lf_stress = np.array(
                    [step_values.data for step_values in temp], dtype="float32"
                )
                lf_res = np.concatenate((lf_deformation, lf_stress), axis=-1)
                store_files("lf_res", lf_res, [1, num_nodes, lf_res.shape[-1]])

            print(
                "Sample num: %s (prestress: %s)" % (sample_num + 1, prestress)
            )

            mt.close_odb()

        mdb.jobs[job_name].setValues(model=model_name)
        del mdb.models[sample_name]
        sample_num += 1

    meta = {}
    meta["features"] = meta_features
    # Each GNN record contains a single mesh frame.
    meta["trajectory_length"] = 1
    meta["field_names"] = list(meta_features)
    meta["total_num_samples"] = sample_num
    meta["collision_radius"] = None

    with open(new_address("meta.json"), "w") as f:
        json.dump(meta, f, indent=2, separators=(", ", ": "))


_export_samples()
