"""Render 3D pointwise mean squared errors with Abaqus/CAE.

Pass an output database followed by file prefixes after the Abaqus argument
separator. Each prefix names an input CSV and the corresponding output PNG.
"""

from __future__ import print_function

import sys
import time

import displayGroupOdbToolset
import numpy as np
from abaqus import session
from abaqusConstants import (
    CONTOURS_ON_DEF,
    ELEMENT_NODAL,
    NODAL,
    OFF,
    ON,
    PNG,
    SCALAR,
    SPECTRUM,
)


class AbaqusJobTools(object):
    """Provide legacy helpers for editing Abaqus meshes and field outputs."""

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
        """Bind a model, job, and viewport for mesh and field operations."""
        self.job_name = job_name
        self.odb_name = job_name + '.odb'
        self.part_name = part_name
        self.model_name = model_name
        self.instance_name = instance_name
        self.mdb = mdb
        self.session = session
        self.viewport = self.session.viewports[viewport_name]

    def job_submit(self, job_name):
        """Submit the named Abaqus job and wait for it to finish."""
        job = self.mdb.jobs[job_name]
        job.submit(consistencyChecking=OFF)
        job.waitForCompletion()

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


def _write_pmse_fields(odb, paths):
    """Store the input errors as nodal scalars and return render targets."""
    odb_instance = odb.rootAssembly.instances['PART-1-1']
    region = odb_instance.elementSets['TIBIA_CARTILAGE_MED-1__PICKEDSET26']
    frames = odb.steps['LOAD'].frames
    stress = (
        frames[-1]
        .fieldOutputs['S']
        .getSubset(region=region, position=ELEMENT_NODAL)
    )
    # Use the same element-nodal ordering as the 3D dataset generator.
    labels, indices = np.unique(
        [value.nodeLabel for value in stress.values], return_inverse=True
    )
    counts = np.bincount(indices)

    fields = []
    for plot_number, (input_path, prefix) in enumerate(paths, start=1):
        values = np.loadtxt(
            input_path, delimiter=',', dtype='float32'
        ).reshape(-1)
        if len(values) != len(indices):
            raise ValueError(
                'Expected %d element-nodal values in %s, got %d'
                % (len(indices), input_path, len(values))
            )
        # Multiple elements can contribute values at the same mesh node.
        # Average their errors to write a single scalar per node.
        nodal_values = np.bincount(indices, weights=values) / counts
        name = 'PMSE' if plot_number == 1 else 'PMSE_%s' % plot_number
        field = frames[0].FieldOutput(name=name, description='', type=SCALAR)
        field.addData(
            position=NODAL,
            instance=odb_instance,
            labels=labels.tolist(),
            data=nodal_values.reshape(-1, 1).tolist(),
        )
        fields.append((name, prefix))
    return fields


def _render_fields(viewport_obj, fields):
    """Export all contours using a shared view and color scale."""
    viewport_obj.odbDisplay.display.setValues(plotState=(CONTOURS_ON_DEF,))
    leaf = displayGroupOdbToolset.LeafFromElementSets(
        elementSets=('PART-1-1.TIBIA_CARTILAGE_MED-1__PICKEDSET26',)
    )
    viewport_obj.odbDisplay.displayGroup.replace(leaf=leaf)
    viewport_obj.view.setValues(
        cameraPosition=(85.8183, 423.226, 45.6801), cameraUpVector=(0, 0, 1)
    )
    # Use the same contour range in every panel for direct comparison.
    viewport_obj.odbDisplay.contourOptions.setValues(
        maxAutoCompute=OFF, maxValue=2, minAutoCompute=OFF, minValue=0
    )
    viewport_obj.view.fitView()
    viewport_obj.odbDisplay.contourOptions.setValues(
        outsideLimitsMode=SPECTRUM
    )

    viewport_obj.odbDisplay.setFrame(step=0, frame=0)

    session.pngOptions.setValues(imageSize=(4000, 2536))
    session.printOptions.setValues(reduceColors=False)
    for plot_number, (name, prefix) in enumerate(fields, start=1):
        # Show the native legend once. All panels use the same contour range.
        viewport_obj.viewportAnnotationOptions.setValues(
            legend=ON if plot_number == 1 else OFF
        )
        viewport_obj.odbDisplay.setPrimaryVariable(
            variableLabel=name, outputPosition=NODAL
        )
        session.printToFile(
            fileName=prefix, format=PNG, canvasObjects=(viewport_obj,)
        )


def main():
    """Render the CSV fields requested by the Abaqus command line."""
    args = sys.argv[1:]
    if '--' in args:
        args = args[args.index('--') + 1 :]
    if len(args) < 2:
        raise SystemExit(
            'Pass -- <database.odb> <plot-prefix> [<plot-prefix> ...]'
        )
    odb_path = args[0]
    paths = [(prefix + '.csv', prefix) for prefix in args[1:]]

    # Open the copy in write mode to add the computed fields to the ODB.
    odb = session.openOdb(name=odb_path, readOnly=False)
    viewport_obj = session.viewports['Viewport: 1']
    viewport_obj.setValues(displayedObject=odb)
    viewport_obj.makeCurrent()

    viewport_obj.viewportAnnotationOptions.setValues(
        triad=OFF,
        legend=OFF,
        title=OFF,
        state=OFF,
        annotations=OFF,
        compass=OFF,
    )

    fields = _write_pmse_fields(odb, paths)
    odb.save()
    odb.close()
    # Reopen the saved fields in read-only mode for rendering.
    odb = session.openOdb(name=odb_path, readOnly=True)
    viewport_obj.setValues(displayedObject=odb)
    _render_fields(viewport_obj, fields)
    odb.close()


main()
