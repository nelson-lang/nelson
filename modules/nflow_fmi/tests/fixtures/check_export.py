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
# Validate and simulate the FMUs exported by NFlow with FMPy.
#   python check_export.py <gain.fmu> <oscillator.fmu>
# ==============================================================================
import sys

import numpy as np
from fmpy import simulate_fmu
from fmpy.validation import validate_fmu

gain, oscillator = sys.argv[1:3]
for fmu in (gain, oscillator):
    problems = validate_fmu(fmu)
    assert not problems, f'{fmu}: {problems}'

step = 0.01
t = np.arange(101) * step
u = np.array(list(zip(t, np.sin(t))), dtype=[('time', float), ('u', float)])
r = simulate_fmu(gain, input=u, stop_time=1.0, output_interval=step, output=['y'])
# The input is held during a step: the output follows it with one step of delay.
expected = 2.0 * np.sin(np.maximum(r['time'] - step, 0.0))
assert np.max(np.abs(r['y'] - expected)) < 1e-9, 'gain output'

r = simulate_fmu(oscillator, stop_time=3.0, output_interval=step, output=['x'])
assert np.max(np.abs(r['x'] - np.cos(r['time']))) < 1e-4, 'oscillator output'
# A communication step shorter than the model step does not speed up the model.
r = simulate_fmu(oscillator, stop_time=3.0, output_interval=step / 4, output=['x'])
assert abs(r['x'][-1] - np.cos(3.0)) < 1e-4, 'oscillator with short steps'
print('ok')
