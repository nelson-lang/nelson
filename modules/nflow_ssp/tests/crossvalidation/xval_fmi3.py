#!/usr/bin/env python3
# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# ==============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
# Cross-validation of an SSP of FMI 3.0 co-simulation FMUs, which no other
# tool simulates as a system: FMPy runs each FMU through its FMI 3.0 API, and
# this script is the master. It reads the SSD of the package and exchanges the
# Float64 values after each communication step (the default NFlow master),
# with the unit conversion implied by the connector units and the linear
# transformation of each connection. The root output connectors are written
# at each communication point to <package>_fmi3.csv.
#   python xval_fmi3.py <package.ssp> <stopTime> <stepSize>
# ==============================================================================
import os
import shutil
import sys
import platform
import sysconfig
import tempfile
import xml.etree.ElementTree as ET
import zipfile

import fmpy.fmi3
from fmpy import extract, read_model_description
from fmpy.fmi3 import FMU3Slave

SSD = '{http://ssp-standard.org/SSP1/SystemStructureDescription}'
SSC = '{http://ssp-standard.org/SSP1/SystemStructureCommon}'

package, stop, step = sys.argv[1], float(sys.argv[2]), float(sys.argv[3])
work = tempfile.mkdtemp()
with zipfile.ZipFile(package) as z:
    z.extractall(work)
system_structure = ET.parse(os.path.join(work, 'SystemStructure.ssd')).getroot()
system = system_structure.find(SSD + 'System')

# Units: value in the base unit = factor * value + offset.
units = {}
for u in system_structure.iter(SSC + 'Unit'):
    b = u.find(SSC + 'BaseUnit')
    units[u.get('name')] = (float(b.get('factor', '1')), float(b.get('offset', '0')))


def connector_units(element):
    """Unit of each connector: on ssc:Float64 (SSP 2.0) or ssc:Real (SSP 1.0)."""
    out = {}
    connectors = element.find(SSD + 'Connectors')
    for c in (connectors if connectors is not None else []):
        t = c.find(SSC + 'Float64')
        if t is None:
            t = c.find(SSC + 'Real')
        out[c.get('name')] = t.get('unit') if t is not None else None
    return out


def platform_tuple():
    """The platform of this Python process. FMPy takes the one of the machine,
    which differs for an x86_64 Python on Windows on ARM."""
    plat = sysconfig.get_platform()
    if plat.startswith('macosx'):
        # a universal Python says 'universal2': ask for the running architecture
        plat = platform.machine() if plat.endswith('universal2') else plat
        return ('aarch64' if 'arm64' in plat else 'x86_64') + '-darwin'
    arch = 'aarch64' if ('arm64' in plat or 'aarch64' in plat) else 'x86_64'
    if plat.startswith('win'):
        return arch + '-windows'
    return arch + '-linux'


fmpy.fmi3.platform_tuple = platform_tuple()
root_units = connector_units(system)
components = {}
for comp in system.find(SSD + 'Elements').findall(SSD + 'Component'):
    md = read_model_description(os.path.join(work, comp.get('source')))
    unzip = extract(os.path.join(work, comp.get('source')))
    mid = md.coSimulation.modelIdentifier
    fmu = FMU3Slave(guid=md.guid, unzipDirectory=unzip, modelIdentifier=mid, instanceName=comp.get('name'))
    vrs = {v.name: v.valueReference for v in md.modelVariables}
    components[comp.get('name')] = {'fmu': fmu, 'vr': vrs, 'units': connector_units(comp), 'dir': unzip}


def convert(value, unit_from, unit_to):
    if unit_from is None or unit_to is None or unit_from == unit_to:
        return value
    f1, o1 = units[unit_from]
    f2, o2 = units[unit_to]
    return (f1 * value + o1 - o2) / f2


connections = []
for c in system.find(SSD + 'Connections').findall(SSD + 'Connection'):
    lt = c.find(SSC + 'LinearTransformation')
    connections.append({'from': (c.get('startElement'), c.get('startConnector')),
                        'to': (c.get('endElement'), c.get('endConnector')),
                        'lt': (float(lt.get('factor', '1')), float(lt.get('offset', '0'))) if lt is not None else None})


def read(element, connector):
    comp = components[element]
    return comp['fmu'].getFloat64([comp['vr'][connector]])[0], comp['units'].get(connector)


def exchange():
    """Values of the component outputs to the component inputs."""
    for c in connections:
        (src, sc), (dst, dc) = c['from'], c['to']
        if not src or not dst:
            continue
        value, unit = read(src, sc)
        value = convert(value, unit, components[dst]['units'].get(dc))
        if c['lt'] is not None:
            value = c['lt'][0] * value + c['lt'][1]
        components[dst]['fmu'].setFloat64([components[dst]['vr'][dc]], [value])


def outputs():
    row = {}
    for c in connections:
        (src, sc), (dst, dc) = c['from'], c['to']
        if src and not dst:
            value, unit = read(src, sc)
            value = convert(value, unit, root_units.get(dc))
            if c['lt'] is not None:
                value = c['lt'][0] * value + c['lt'][1]
            row[dc] = value
    return row


for comp in components.values():
    comp['fmu'].instantiate()
    comp['fmu'].enterInitializationMode(startTime=0.0, stopTime=stop)
exchange()
for comp in components.values():
    comp['fmu'].exitInitializationMode()
names = sorted(root_units)
rows = [(0.0, outputs())]
n = int(round(stop / step))
for k in range(n):
    exchange()
    for comp in components.values():
        comp['fmu'].doStep(currentCommunicationPoint=k * step, communicationStepSize=step)
    rows.append(((k + 1) * step, outputs()))
for comp in components.values():
    comp['fmu'].terminate()
    comp['fmu'].freeInstance()
    shutil.rmtree(comp['dir'], ignore_errors=True)
shutil.rmtree(work, ignore_errors=True)

out = package[:-len('.ssp')] + '_fmi3.csv'
with open(out, 'w') as f:
    f.write('time,' + ','.join(names) + '\n')
    for t, row in rows:
        f.write('%.17g,' % t + ','.join('%.17g' % row[name] for name in names) + '\n')
print(out)
