%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
%=============================================================================
% SignalGenerator: a configurable periodic source. Waveform is
% sine, square or sawtooth; Amplitude scales it; Units says how Frequency is
% given: 'rad/sec' (default) or 'Hertz'. Sampled at 0.1 s over [0, 1].
%=============================================================================
tvec = (0:10) * 0.1;

% --- sine, A = 2, f = 1 Hz: 2*sin(2*pi*t) ---
evalin('base', 'clear(''sg_out'')');
d = struct();
d.format = 'nflow-3';
d.blocks = {...
  struct('id', 'g', 'type', 'SignalGenerator', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Waveform', 'sine', 'Amplitude', 2, 'Frequency', 1, 'Units', 'Hertz')), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'sg_out', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {struct('from', 'g', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.1; d.duration = 1.0; d.solver = 'discrete'; d.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
y = evalin('base', 'sg_out'); y = y(:)';
assert_isequal(numel(y), numel(tvec));
assert_istrue(max(abs(y - 2 * sin(2 * pi * tvec))) < 1e-6);
evalin('base', 'clear(''sg_out'')');

% --- square, A = 1, f = 1 Hz: the period opens LOW and turns at its half ---
evalin('base', 'clear(''sg_out'')');
d2 = d;
d2.blocks{1}.params.Waveform = 'square';
d2.blocks{1}.params.Amplitude = 1;
r2 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d2)));
assert_isequal(r2.status, 'done');
y2 = evalin('base', 'sg_out'); y2 = y2(:)';
% Read from the phase, not from sin(): sin(pi) is a positive residue in binary
% and would put the turn one sample late.
sq = 1 - 2 * double((tvec - floor(tvec)) < 0.5);
assert_istrue(max(abs(y2 - sq)) < 1e-6);
evalin('base', 'clear(''sg_out'')');

% --- sawtooth, A = 1, f = 1 Hz: ramps DOWN from +1 to -1 ---
evalin('base', 'clear(''sg_out'')');
d3 = d;
d3.blocks{1}.params.Waveform = 'sawtooth';
d3.blocks{1}.params.Amplitude = 1;
r3 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d3)));
assert_isequal(r3.status, 'done');
y3 = evalin('base', 'sg_out'); y3 = y3(:)';
saw = 1 - 2 * (tvec - floor(tvec));
assert_istrue(max(abs(y3 - saw)) < 1e-6);
evalin('base', 'clear(''sg_out'')');

% --- Units 'rad/sec' (the default): Frequency 2*pi is the 1 Hz sine ---
d4 = d;
d4.blocks{1}.params = rmfield(d4.blocks{1}.params, 'Units');
d4.blocks{1}.params.Frequency = 2 * pi;
r4 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d4)));
assert_isequal(r4.status, 'done');
y4 = evalin('base', 'sg_out'); y4 = y4(:)';
assert_istrue(max(abs(y4 - 2 * sin(2 * pi * tvec))) < 1e-6);
% Square in rad/sec: 2*pi rad/s turns at every half second, like 1 Hz.
d4.blocks{1}.params.Waveform = 'square';
d4.blocks{1}.params.Amplitude = 1;
r4 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d4)));
y4 = evalin('base', 'sg_out'); y4 = y4(:)';
assert_istrue(max(abs(y4 - sq)) < 1e-6);
evalin('base', 'clear(''sg_out'')');

% --- a model without format is nflow-3: Frequency 1 without Units is 1 rad/s ---
d5 = rmfield(d, 'format');
d5.blocks{1}.params = rmfield(d5.blocks{1}.params, 'Units');
r5 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d5)));
assert_isequal(r5.status, 'done');
y5 = evalin('base', 'sg_out'); y5 = y5(:)';
assert_istrue(max(abs(y5 - 2 * sin(tvec))) < 1e-6);
evalin('base', 'clear(''sg_out'')');
% --- nflow-2 is no longer read ---
d5.format = 'nflow-2';
r5 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d5)));
assert_isequal(r5.status, 'error');
assert_istrue(contains(r5.reason, 'Format ''nflow-2'' is no longer read'));
%=============================================================================
