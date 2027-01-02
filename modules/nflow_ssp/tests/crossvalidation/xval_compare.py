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
# Compare the NFlow trajectories with OMSimulator (<root>/oms/<package>.csv)
# and FMPy (<root>/<package>_fmpy.csv) at the NFlow output points. A tool that
# records more points is read at the last value at or before each instant (the
# value after an event at that instant). The tool column is the output of the
# component that drives the root connector. Where a tool skips a semantic of
# SSP (unit conversion, linear transformation), the comparison applies it to
# the tool values. Writes <root>/compare.json.
#   python xval_compare.py <root>
# ==============================================================================
import csv
import json
import os
import sys

import numpy as np

root = sys.argv[1]


def load(path):
    with open(path) as f:
        rows = list(csv.reader(f))
    head = [h.strip('"') for h in rows[0]]
    data = np.array([[float(x) for x in r] for r in rows[1:] if r], dtype=float)
    return head, data


def col(head, data, suffix):
    for i, h in enumerate(head):
        if h == suffix or h.endswith('.' + suffix):
            return data[:, i]
    raise KeyError(suffix)


def sample(t_ref, t, y):
    idx = np.searchsorted(t, t_ref + 1e-9, side='right') - 1
    return y[np.clip(idx, 0, len(t) - 1)]


def same(y):
    return y


REF = {'vdp_x0': ('VanDerPol.x0', same), 'ball_h': ('BouncingBall.h', same), 'decay_x': ('Dahlquist.x', same)}
# OMSimulator passes a value from m to mm without conversion: the conversion is
# applied to its values here.
SC_OMS = {'height_mm': ('Gauge.Float64_continuous_output', lambda y: 1000.0 * y),
          'depth': ('Gauge.Float64_discrete_output', same)}
# FMPy applies neither the unit conversion nor the linear transformation
# (depth = -1 * h + 1): both are applied to its values here.
SC_FMPY = {'height_mm': ('Gauge.Float64_continuous_output', lambda y: 1000.0 * y),
           'depth': ('Gauge.Float64_discrete_output', lambda y: 1.0 - y)}
GAIN = {'b': ('Gain.b', same)}
comparisons = []
for v in ['ssp10', 'ssp20']:
    comparisons += [
        ('ReferenceFmus ' + v, 'ReferenceFmus_nflow.csv', 'oms/ReferenceFmus_%s.csv' % v, 'OMSimulator', REF),
        ('ReferenceFmus2 ' + v, 'ReferenceFmus2_nflow.csv', 'oms/ReferenceFmus2_%s.csv' % v, 'OMSimulator', REF),
        ('GainChain ' + v, 'GainChain_nflow.csv', 'oms/GainChain_%s.csv' % v, 'OMSimulator', GAIN),
        # OMSimulator runs the feedthrough chain within the step: NFlow with
        # iterative coupling.
        ('SignalConditioning2 ' + v, 'SignalConditioning2_iter_nflow.csv', 'oms/SignalConditioning2_%s.csv' % v,
         'OMSimulator', SC_OMS)]
# FMPy exchanges the values after the step, as the default NFlow master.
comparisons += [
    ('ReferenceFmus2 ssp10', 'ReferenceFmus2_nflow.csv', 'ReferenceFmus2_ssp10_fmpy.csv', 'FMPy', REF),
    ('SignalConditioning2 ssp10', 'SignalConditioning2_nflow.csv', 'SignalConditioning2_ssp10_fmpy.csv', 'FMPy',
     SC_FMPY)]
# The FMI 3.0 SignalConditioning, which no tool simulates as a system: FMPy
# runs the FMI 3.0 FMUs under the master of xval_fmi3.py, which applies the
# unit conversion and the linear transformation and writes the root connectors.
comparisons += [('SignalConditioning ' + v, 'SignalConditioning_nflow.csv', 'SignalConditioning_%s_fmi3.csv' % v,
                 'FMPy FMI 3.0', {'height_mm': ('height_mm', same), 'depth': ('depth', same)})
                for v in ['ssp10', 'ssp20']]
# FMI 2.0 cases left out on this platform have no NFlow trajectories.
comparisons = [c for c in comparisons if os.path.isfile(os.path.join(root, c[1]))]
results = []
for title, nfile, tfile, tool, mapping in comparisons:
    entry = {'case': title, 'tool': tool}
    if not os.path.isfile(os.path.join(root, tfile)):
        entry['error'] = 'no result file ' + tfile
        results.append(entry)
        continue
    nh, nd = load(os.path.join(root, nfile))
    th, td = load(os.path.join(root, tfile))
    tn = nd[:, 0]
    t = td[:, 0]
    # FMPy has no point at the start time, and its connectors start at 0 (no
    # exchange of the initial values): its first point is left out.
    first = t[1] if tool == 'FMPy' else t[0]
    mask = (tn >= first - 1e-9) & (tn <= t[-1] + 1e-9)
    entry['points'] = int(mask.sum())
    entry['maxRel'] = 0.0
    for s, (suffix, f) in mapping.items():
        yn = nd[mask, nh.index(s)]
        err = np.abs(f(sample(tn[mask], t, col(th, td, suffix))) - yn)
        rel = float(err.max()) / max(1.0, float(np.max(np.abs(yn))))
        entry[s] = rel
        entry['maxRel'] = max(entry['maxRel'], rel)
    results.append(entry)
    print('%-26s %-12s %s' % (title, tool, json.dumps({k: v for k, v in entry.items() if k not in ('case', 'tool')})))
with open(os.path.join(root, 'compare.json'), 'w') as f:
    json.dump(results, f, indent=1)
