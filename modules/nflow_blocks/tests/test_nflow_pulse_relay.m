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
% Blocks exposed in the palette: pulse (Pulse Generator) and Relay
% (two-threshold latching switch).
%=============================================================================
% --- pulse: Amplitude 2, Period 1, Width 50% -> +2 for the first half period ---
tvec = (0:40) * 0.05;
evalin('base', 'clear(''p_out'')');
d = struct();
d.blocks = {...
  struct('id', 'p', 'type', 'DiscretePulseGenerator', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Amplitude', 2, 'Period', 1, 'Width', 50, 'StartTime', 0, 'Offset', 0)), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'p_out', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {struct('from', 'p', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.05; d.duration = 2.0; d.solver = 'discrete'; d.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
y = evalin('base', 'p_out'); y = y(:)';
assert_isequal(numel(y), numel(tvec));
pexp = 2 * double(mod(tvec, 1) < 0.5);
assert_istrue(max(abs(y - pexp)) < 1e-9);
evalin('base', 'clear(''p_out'')');

% --- Relay: sine amp 2 latches between OffOutputValue=0 and OnOutputValue=1 ---
evalin('base', 'clear(''r_out'')');
d2 = struct();
d2.blocks = {...
  struct('id', 's', 'type', 'Sin', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Amplitude', 2, 'Frequency', 2 * pi)), ...
  struct('id', 'r', 'type', 'Relay', 'inputs', 1, 'outputs', 1, ...
    'params', struct('OnSwitchValue', 1, 'OffSwitchValue', -1, 'OnOutputValue', 1, 'OffOutputValue', 0)), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'r_out', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
d2.connections = {struct('from', 's', 'to', 'r', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'r', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
d2.sampleTime = 0.02; d2.duration = 2.0; d2.solver = 'discrete'; d2.variables = struct();
r2 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d2)));
assert_isequal(r2.status, 'done');
yr = evalin('base', 'r_out'); yr = yr(:)';
% Expected latching: the relay is direct feedthrough, so it answers the input of
% the SAME step and only holds the latched branch inside the dead band. It used
% to emit the branch committed one step earlier, which delayed every switch by a
% step and disagreed with the C/Rust the block emits.
u = 2 * sin(2 * pi * (0:100) * 0.02);
s = 0; exp2 = zeros(1, numel(u));
for k = 1:numel(u)
  if u(k) >= 1
    s = 1;
  elseif u(k) <= -1
    s = 0;
  end
  exp2(k) = s;
end
assert_isequal(numel(yr), numel(exp2));
assert_istrue(max(abs(yr - exp2)) < 1e-9);
assert_isequal(max(yr), 1);
assert_isequal(min(yr), 0);
evalin('base', 'clear(''r_out'')');

% --- Relay with the defaults of the de facto standard: both switch points are
% eps (an expression), outputs 1 and 0; other output values are taken as given.
d3 = d2;
d3.format = 'nflow-3';
d3.blocks{2}.params = struct('OnOutputValue', 5, 'OffOutputValue', -3);
r3 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d3)));
assert_isequal(r3.status, 'done');
yr3 = evalin('base', 'r_out'); yr3 = yr3(:)';
s = -3; exp3 = zeros(1, numel(u));
for k = 1:numel(u)
  if u(k) >= eps
    s = 5;
  elseif u(k) <= eps
    s = -3;
  end
  exp3(k) = s;
end
assert_istrue(max(abs(yr3 - exp3)) < 1e-9);
evalin('base', 'clear(''r_out'')');
d3.blocks{2}.params = struct('OnSwitchValue', 'eps', 'OffSwitchValue', '-eps');
r3 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d3)));
assert_isequal(r3.status, 'done');
evalin('base', 'clear(''r_out'')');

% --- the historic parameter names are refused, naming the standard ones ---
names = {'uHigh', 'OnSwitchValue'; 'uLow', 'OffSwitchValue'; 'yHigh', 'OnOutputValue'; 'yLow', 'OffOutputValue'};
for k = 1:size(names, 1)
  d4 = d3;
  d4.blocks{2}.params = struct(names{k, 1}, 1);
  msg = '';
  try
    r4 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d4)));
    msg = jsonencode(r4);
  catch e
    msg = e.message;
  end
  assert_istrue(~isempty(strfind(msg, names{k, 1})));
  assert_istrue(~isempty(strfind(msg, names{k, 2})));
end

% --- OnSwitchValue below OffSwitchValue is refused ---
d5 = d3;
d5.blocks{2}.params = struct('OnSwitchValue', -1, 'OffSwitchValue', 1);
msg = '';
try
  r5 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d5)));
  msg = jsonencode(r5);
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'OnSwitchValue must be greater than or equal to OffSwitchValue')));

% --- palette/catalog exposure: both types resolve through add_block ---
bdclose('all');
new_system('mpr');
p = add_block('nflow/source/DiscretePulseGenerator', 'mpr/P');
assert_isequal(p, 'mpr/P');
h = add_block('nflow/nonlinear/Relay', 'mpr/R');
assert_isequal(h, 'mpr/R');
assert_isequal(get_param('mpr/P', 'BlockType'), 'DiscretePulseGenerator');
assert_isequal(get_param('mpr/R', 'BlockType'), 'Relay');
bdclose('all');
%=============================================================================
