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
# Cross-validation, FMPy side: read and validate every SSP of <root> (FMPy
# validates against the SSP 1.0 schemas only), then simulate the packages of
# FMI 2.0 co-simulation FMUs (FMPy simulates no other) and write their
# trajectories as <case>_ssp10_fmpy.csv. Writes <root>/fmpy_report.json.
#   python xval_fmpy.py <root>
# ==============================================================================
import glob
import json
import os
import sys

from fmpy.ssp.ssd import ParameterSet, find_components, get_connections, read_ssd
from fmpy.ssp.simulation import simulate_ssp

root = sys.argv[1]
report = {'packages': {}, 'simulations': {}}


def bound_parameters(ssd):
    """The parameters of the component bindings, named <component>.<name>
    (simulate_ssp applies a parameter set passed to it, not the bindings)."""
    merged = ParameterSet(name='bindings')
    for comp in find_components(ssd.system):
        for binding in comp.parameterBindings:
            for ps in binding.parameterValues:
                for p in ps.parameters:
                    p.name = comp.name + '.' + p.name
                    merged.parameters.append(p)
    return merged


for ssp in sorted(glob.glob(os.path.join(root, '*.ssp'))):
    entry = {}
    try:
        read_ssd(ssp, validate=True)
        entry['validate'] = 'ok'
    except Exception as e:
        entry['validate'] = 'error: ' + str(e).replace('\n', ' ')[:300]
    try:
        ssd = read_ssd(ssp, validate=False)
        entry['read'] = 'ok'
        entry['version'] = ssd.version
        entry['components'] = [c.name for c in find_components(ssd.system)]
        entry['connections'] = len(get_connections(ssd.system))
    except Exception as e:
        entry['read'] = 'error: ' + str(e).replace('\n', ' ')[:300]
    report['packages'][os.path.basename(ssp)] = entry

# FMPy records, at the start time of each step, the values reached at its
# end: the time column is moved one step forward to the output instant.
for name, stop, step in [('ReferenceFmus2_ssp10.ssp', 5.0, 0.01), ('SignalConditioning2_ssp10.ssp', 3.0, 0.01)]:
    ssp = os.path.join(root, name)
    if not os.path.isfile(ssp):  # FMI 2.0 cases left out on this platform
        continue
    try:
        ssd = read_ssd(ssp, validate=False)
        res = simulate_ssp(ssp, stop_time=stop, step_size=step, parameter_set=bound_parameters(ssd))
        cols = [c for c in res.dtype.names if c != 'time']
        out = os.path.join(root, name.replace('.ssp', '_fmpy.csv'))
        with open(out, 'w') as f:
            f.write('time,' + ','.join(cols) + '\n')
            for i in range(len(res)):
                f.write('%.17g,' % (res['time'][i] + step) + ','.join('%.17g' % float(res[c][i]) for c in cols) + '\n')
        report['simulations'][name] = 'ok'
    except Exception as e:
        report['simulations'][name] = 'error: ' + str(e).replace('\n', ' ')[:300]

with open(os.path.join(root, 'fmpy_report.json'), 'w') as f:
    json.dump(report, f, indent=1)
print(json.dumps(report, indent=1))
