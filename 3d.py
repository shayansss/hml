"""Run the 3D knee load sweep with Abaqus/CAE.

The hf mode exports load inputs and final stress and strain. The lf mode
exports final nodal displacement. The sweeps use the same load sequence so
their outputs can be joined by sample order.
"""

from __future__ import print_function

import os
import sys
import time

import numpy as np
from abaqus import mdb, openMdb, session
from abaqusConstants import COMPLETED, ELEMENT_NODAL, NODAL, OFF


class AbaqusJobTools(object):
    """Manage Abaqus jobs and read field outputs from the knee model."""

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
        """Bind the knee model, load job, and viewport to this helper."""
        self.job_name = job_name
        self.odb_name = job_name + '.odb'
        self.part_name = part_name
        self.model_name = model_name
        self.instance_name = instance_name
        self.mdb = mdb
        self.session = session
        self.viewport = self.session.viewports[viewport_name]

    def job_submit(self, job_name):
        """Wait for the job and raise if Abaqus did not complete it."""
        job = self.mdb.jobs[job_name]
        job.submit(consistencyChecking=OFF)
        job.waitForCompletion()
        if job.status != COMPLETED:
            raise RuntimeError('Abaqus job %s did not complete' % job_name)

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
            temp.append(s.dataDouble[0])
            temp.append(s.dataDouble[1])

        return temp

    def extract_nodal_values(self, frame_num=-1, step_name='Main', odb=''):
        """Return the first two coordinate components with each node label."""
        if odb == '':
            odb = self.open_odb(self.odb_name)
        temp = []
        coordinates = self.output_values(odb, step_name, frame_num, 'COORD')
        for s in coordinates:
            temp.append(s.nodeLabel)
            temp.append(s.dataDouble[0])
            temp.append(s.dataDouble[1])

        return temp

    def integration_points_values(
        self, parameters=['LE22'], frame_num=-1, step_name='UC', odb=''
    ):
        """Return value, element, point records grouped by output field."""
        if odb == '':
            odb = self.open_odb(self.odb_name)
        temp = []
        for sdv in parameters:
            temp.append([])
            output_values = self.output_values(odb, step_name, frame_num, sdv)
            for output_val in output_values:
                temp[-1].append(
                    [
                        output_val.data,
                        output_val.elementLabel,
                        output_val.integrationPoint,
                    ]
                )

        return temp


def main():
    """Export the selected 3D fidelity and its runtime for each load."""
    analysis_type = sys.argv[-1]
    part_name, instance_name = 'femur_cartilage', 'femur_cartilage-1'
    input_path = 'input_3d.csv'

    if analysis_type == 'hf':
        output_path = 'output_3d_highfidelity.csv'
        job_name, model_name = 'Job-1', 'OpenKnee_model'

    else:
        output_path = 'output_3d_lowfidelity.csv'
        job_name, model_name = (
            'Job-1_lowfidelity',
            'OpenKnee_model_lowfidelity',
        )

    source_dir = os.environ.get('HML_SOURCE_DIR', os.getcwd())
    openMdb(pathName=os.path.join(source_dir, 'Open_knee_native.cae'))

    model_obj = mdb.models[model_name]
    mt = AbaqusJobTools(
        job_name, part_name, instance_name, model_name, mdb, session
    )  # main tools of Abaqus

    iteration_number = 100

    open(output_path, 'w').close()
    open('time_' + output_path, 'w').close()
    if analysis_type == 'hf':
        open(input_path, 'w').close()

    # Keep the high- and low-fidelity sweeps paired by load and row order.
    np.random.seed(14)
    cf2_list = np.random.uniform(-900.0, -400.0, iteration_number)

    time_span = 10

    for sample_number, cf2 in enumerate(cf2_list, start=1):
        model_obj.loads['Static_Load'].setValues(cf2=cf2)

        model_obj.steps['LOAD'].setValues(
            timePeriod=time_span, initialInc=time_span / 2, maxInc=time_span
        )

        start_time = time.time()
        mt.job_submit(job_name)
        elapsed = time.time() - start_time
        with open('time_' + output_path, 'a') as output_file:
            np.savetxt(output_file, [elapsed], delimiter=",")

        odb = mt.open_odb(mt.odb_name)
        final_frame = odb.steps['LOAD'].frames[-1]

        if analysis_type == 'hf':
            temp = np.array([[cf2]], dtype="float32")
            with open(input_path, 'a') as input_file:
                np.savetxt(input_file, temp, delimiter=",")

            # Export element-nodal HF responses in the order used by contours.
            region = odb.rootAssembly.instances['PART-1-1'].elementSets[
                'TIBIA_CARTILAGE_MED-1__PICKEDSET26'
            ]
            stress_values = (
                final_frame.fieldOutputs['S']
                .getSubset(region=region, position=ELEMENT_NODAL)
                .values
            )
            strain_values = (
                final_frame.fieldOutputs['LE']
                .getSubset(region=region, position=ELEMENT_NODAL)
                .values
            )

            temp = []
            for stress, strain in zip(stress_values, strain_values):
                temp.append(
                    np.array(
                        [
                            stress.data[0],
                            stress.data[1],
                            stress.data[2],
                            strain.data[0],
                            strain.data[1],
                            strain.data[2],
                        ],
                        dtype="float32",
                    )
                )

            temp = np.array(temp, dtype="float32")
            with open(output_path, 'a') as output_file:
                np.savetxt(output_file, temp, delimiter=",")

        else:
            # The hybrid surrogate uses LF nodal displacements as its inputs.
            region = odb.rootAssembly.instances['PART-1-1'].nodeSets[
                'TIBIA_CARTILAGE_MED-1__PICKEDSET26'
            ]
            displacement_values = (
                final_frame.fieldOutputs['U']
                .getSubset(region=region, position=NODAL)
                .values
            )
            temp = []
            for displacement in displacement_values:
                temp.append(np.array(displacement.data[0:3], dtype="float32"))

            temp = np.array(temp, dtype="float32")
            with open(output_path, 'a') as input_file:
                np.savetxt(input_file, temp, delimiter=",")

        print(sample_number, temp.shape)

        mt.close_odb()


main()
