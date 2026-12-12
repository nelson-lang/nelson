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
% Solver configuration of the de facto standard stored as model fields:
% MaxOrder, SolverJacobianMethodControl, MaxConsecutiveZCs /
% ConsecutiveZCsStepRelTol / MaxConsecutiveZCsMsg, MaxConsecutiveMinStep,
% EnableFixedStepZeroCrossing, OutputOption / OutputTimes / Refine, and the
% VariableStepDiscrete solver. set_param / get_param round trip, run-time
% checks naming the field, and the effect of each setting on a run.
%=============================================================================
w = 2 * pi;
mkOsc = @(solver) struct('blocks', {{ ...
  struct('id', 'i1', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 1)), ...
  struct('id', 'i2', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 0)), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, ...
    'params', struct('Gain', -w * w)), ...
  struct('id', 'wS', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ycfk', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))}}, ...
  'connections', {{ ...
    struct('from', 'i2', 'to', 'i1', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'i1', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'i2', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'i1', 'to', 'wS', 'fromIndex', 0, 'toIndex', 0)}}, ...
  'sampleTime', 0.2, 'duration', 3, 'runtime', 3, ...
  'solver', solver, 'variables', struct());
% x' = Switch(hi, x, lo): hi when x >= 0, lo otherwise (a state event at x = 0).
mkSwitch = @(solver, x0, hi, lo) struct('blocks', {{ ...
  struct('id', 'ch', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', hi)), ...
  struct('id', 'cl', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', lo)), ...
  struct('id', 'sw', 'type', 'Switch', 'inputs', 3, 'outputs', 1, 'params', struct('Threshold', 0)), ...
  struct('id', 'ix', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', x0)), ...
  struct('id', 'wS', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ycfk', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))}}, ...
  'connections', {{ ...
    struct('from', 'ch', 'to', 'sw', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'ix', 'to', 'sw', 'fromIndex', 0, 'toIndex', 1), ...
    struct('from', 'cl', 'to', 'sw', 'fromIndex', 0, 'toIndex', 2), ...
    struct('from', 'sw', 'to', 'ix', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'ix', 'to', 'wS', 'fromIndex', 0, 'toIndex', 0)}}, ...
  'sampleTime', 0.1, 'duration', 1, 'runtime', 1, ...
  'solver', solver, 'variables', struct());
%=============================================================================
function [y, r] = runCfg(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  assert_isequal(r.status, 'done');
  y = evalin('base', 'ycfk');
  y = y(:);
end
function r = runErr(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  assert_isequal(r.status, 'error');
end
%=============================================================================
% set_param / get_param: defaults, round trip, '' restores the default,
% invalid values refused with a message naming the parameter.
bdclose('all');
new_system('slvkeys');
defaults = {'MaxOrder', '5'; 'SolverJacobianMethodControl', 'auto'; ...
  'MaxConsecutiveZCs', '1000'; 'MaxConsecutiveZCsMsg', 'error'; ...
  'MaxConsecutiveMinStep', '1'; 'EnableFixedStepZeroCrossing', 'on'; ...
  'OutputOption', 'SpecifiedOutputTimes'; 'OutputTimes', '[]'; 'Refine', '1'};
for k = 1:size(defaults, 1)
  assert_isequal(get_param('slvkeys', defaults{k, 1}), defaults{k, 2});
end
set_param('slvkeys', 'MaxOrder', 3, 'SolverJacobianMethodControl', 'SparsePerturbation', ...
  'MaxConsecutiveZCs', 20, 'ConsecutiveZCsStepRelTol', 1e-6, 'MaxConsecutiveZCsMsg', 'warning', ...
  'MaxConsecutiveMinStep', 4, 'EnableFixedStepZeroCrossing', 'off', ...
  'OutputOption', 'AdditionalOutputTimes', 'OutputTimes', '[0.25 0.5 1]', 'Refine', 2);
assert_isequal(get_param('slvkeys', 'MaxOrder'), '3');
assert_isequal(get_param('slvkeys', 'SolverJacobianMethodControl'), 'SparsePerturbation');
assert_isequal(get_param('slvkeys', 'MaxConsecutiveZCs'), '20');
assert_isapprox(str2double(get_param('slvkeys', 'ConsecutiveZCsStepRelTol')), 1e-6, 1e-15);
assert_isequal(get_param('slvkeys', 'MaxConsecutiveZCsMsg'), 'warning');
assert_isequal(get_param('slvkeys', 'MaxConsecutiveMinStep'), '4');
assert_isequal(get_param('slvkeys', 'EnableFixedStepZeroCrossing'), 'off');
assert_isequal(get_param('slvkeys', 'OutputOption'), 'AdditionalOutputTimes');
assert_isequal(get_param('slvkeys', 'OutputTimes'), '[0.25 0.5 1]');
assert_isequal(get_param('slvkeys', 'Refine'), '2');
set_param('slvkeys', 'MaxOrder', '');
assert_isequal(get_param('slvkeys', 'MaxOrder'), '5');
bad = {'MaxOrder', '0', 'an integer from 1 to 5'; 'MaxOrder', '2.5', 'an integer from 1 to 5'; ...
  'SolverJacobianMethodControl', 'Analytical', '''FullPerturbation'''; ...
  'MaxConsecutiveZCsMsg', 'loud', '''none'', ''warning'' or ''error'''; ...
  'ConsecutiveZCsStepRelTol', '0', 'a number greater than 0'; ...
  'OutputTimes', '[0 a]', 'a vector of times'; 'Refine', '0', 'an integer'};
for k = 1:size(bad, 1)
  msg = '';
  try
    set_param('slvkeys', bad{k, 1}, bad{k, 2});
  catch e
    msg = e.message;
  end
  assert_istrue(contains(msg, ['''', bad{k, 1}, '''']));
  assert_istrue(contains(msg, bad{k, 3}));
end
bdclose('all');
%=============================================================================
% Run-time check: a wrong stored value is an error naming the field.
d = mkOsc('ode45');
d.maxOrder = 9;
r = runErr(d);
assert_istrue(contains(r.reason, 'maxOrder'));
d = mkOsc('ode45');
d.outputOption = 'EveryStep';
r = runErr(d);
assert_istrue(contains(r.reason, 'outputOption'));
%=============================================================================
% VariableStepDiscrete: only the sample hits of the discrete blocks are steps.
% Two unit delays at 0.2 s and 0.3 s on a 0.1 s base step: hits at 0, 0.2,
% 0.3, 0.4, 0.6, 0.8, 0.9, 1.0, 1.2 instead of every 0.1 s.
dd = struct('blocks', {{ ...
  struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 1)), ...
  struct('id', 'u2', 'type', 'UnitDelay', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 0, 'SampleTime', 0.2)), ...
  struct('id', 'u3', 'type', 'UnitDelay', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 0, 'SampleTime', 0.3)), ...
  struct('id', 's', 'type', 'Sum', 'inputs', 2, 'outputs', 1, 'params', struct('Inputs', '++')), ...
  struct('id', 'wS', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ycfk', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))}}, ...
  'connections', {{ ...
    struct('from', 'c', 'to', 'u2', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'c', 'to', 'u3', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'u2', 'to', 's', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'u3', 'to', 's', 'fromIndex', 0, 'toIndex', 1), ...
    struct('from', 's', 'to', 'wS', 'fromIndex', 0, 'toIndex', 0)}}, ...
  'sampleTime', 0.1, 'duration', 1.2, 'runtime', 1.2, ...
  'solver', 'FixedStepDiscrete', 'variables', struct());
yFix = runCfg(dd);
assert_isequal(numel(yFix), 13);
dd.solver = 'VariableStepDiscrete';
[yVar, rVar] = runCfg(dd);
assert_istrue(~isfield(rVar, 'warnings'));
assert_isequal(yVar, yFix([1 3 4 5 7 9 10 11 13]));
%=============================================================================
% OutputOption / OutputTimes / Refine (variable-step).
t = (0:0.2:3)';
y = runCfg(mkOsc('ode45'));
assert_isequal(numel(y), numel(t));
d = mkOsc('ode45');
d.outputOption = 'RefineOutputTimes';
d.refine = 4;
y = runCfg(d);
tr = (0:0.05:3)';
assert_isequal(numel(y), numel(tr));
assert_istrue(max(abs(y - cos(w * tr))) < 1e-3);
d = mkOsc('ode45');
d.outputOption = 'AdditionalOutputTimes';
d.outputTimes = [0.05, 0.33, 1.0, 2.9];
y = runCfg(d);
ta = sort([t; 0.05; 0.33; 2.9]);
assert_isequal(numel(y), numel(ta));
assert_istrue(max(abs(y - cos(w * ta))) < 1e-3);
d = mkOsc('ode45');
d.outputOption = 'SpecifiedOutputTimes';
d.outputTimes = [0.5, 1.0, 1.5, 2.25];
y = runCfg(d);
ts = [0; 0.5; 1.0; 1.5; 2.25];
assert_isequal(numel(y), numel(ts));
assert_istrue(max(abs(y - cos(w * ts))) < 1e-3);
% A fixed-step run keeps its grid.
d = mkOsc('ode4');
d.outputOption = 'RefineOutputTimes';
d.refine = 4;
y = runCfg(d);
assert_isequal(numel(y), numel(t));
%=============================================================================
% SolverJacobianMethodControl: the sparse finite-difference Jacobian gives
% the result of the dense one (native implicit solvers), and runs CVODES.
for s = {'ode1be', 'ode23s', 'ode23t', 'ode23tb', 'variableStiff'}
  d = mkOsc(s{1});
  d.solverJacobianMethodControl = 'FullPerturbation';
  yDense = runCfg(d);
  d.solverJacobianMethodControl = 'SparsePerturbation';
  ySparse = runCfg(d);
  if strcmp(s{1}, 'variableStiff')
    assert_istrue(max(abs(ySparse - yDense)) < 1e-4);
  else
    assert_istrue(max(abs(ySparse - yDense)) < 1e-10);
  end
end
%=============================================================================
% MaxOrder bounds the BDF order of the stiff CVODES solver (order 1 on an
% oscillator needs a loose tolerance to stay within the CVODES step budget).
d = mkOsc('variableStiff');
d.relTol = 1e-3;
d.absTol = 1e-6;
d.maxOrder = 1;
y1 = runCfg(d);
d.maxOrder = 5;
y5 = runCfg(d);
assert_istrue(max(abs(y5 - cos(w * t))) < 5e-2);
assert_istrue(~isequal(y1, y5));
%=============================================================================
% MaxConsecutiveMinStep: the first MinStep violation stops the run by
% default; a larger limit accepts the violations before it.
d = mkOsc('ode45');
d.relTol = 1e-12;
d.absTol = 1e-14;
d.minStep = 0.1;
r = runErr(d);
assert_istrue(contains(r.reason, 'MinStep'));
d.maxConsecutiveMinStep = 1000000;
runCfg(d);
%=============================================================================
% Consecutive zero crossings: x' = -1 above 0, +1 below, from x = 0.1, chatters
% around 0 from t = 0.1.
% With 'warning' / 'none' the run goes on: root location is suspended until
% the next output instant and the solver steps through the chattering.
d = mkSwitch('ode45', 0.1, -1, 1);
d.duration = 0.3;
d.runtime = 0.3;
d.absTol = 1e-6;
d.maxConsecutiveZCs = 10;
d.consecutiveZCsStepRelTol = 1e-3;
r = runErr(d);
assert_istrue(contains(r.reason, 'MaxConsecutiveZCs'));
d.maxConsecutiveZCsMsg = 'warning';
[y, r] = runCfg(d);
assert_isequal(r.warnings(1).code, 'consecutiveZeroCrossings');
assert_istrue(max(abs(y(2:end))) < 1e-2);
d.maxConsecutiveZCsMsg = 'none';
[~, r] = runCfg(d);
assert_istrue(~isfield(r, 'warnings'));
%=============================================================================
% EnableFixedStepZeroCrossing: x' = 3 above 0, 1 below, from x = -0.55 (exact
% x(1) = 1.35). 'on' locates the crossing at t = 0.55 inside the step; 'off'
% lets the RK4 step straddle it, on the same output grid.
d = mkSwitch('ode4', -0.55, 3, 1);
yOn = runCfg(d);
d.enableFixedStepZeroCrossing = 'off';
yOff = runCfg(d);
assert_isequal(numel(yOff), numel(yOn));
assert_istrue(abs(yOff(end) - 1.35) > 1e-3);
assert_istrue(abs(yOn(end) - 1.35) < abs(yOff(end) - 1.35));
assert_isequal(yOn(1:6), yOff(1:6));
%=============================================================================
% sim() options: the same keys as name-value pairs, for this call only.
model = [tempname(), '.nflow'];
json = ['{"version":"1.0.0","format":"nflow-3","name":"SolverKeysSim",', ...
  '"solver":"ode45","sampleTime":0.1,"runtime":1.0,"blocks":[', ...
  '{"id":"c","type":"Constant","x":50,"y":100,"rotation":0,', ...
  '"inputs":0,"outputs":1,"params":{"Value":1}},', ...
  '{"id":"ig","type":"Integrator","x":150,"y":100,"rotation":0,', ...
  '"inputs":1,"outputs":1,"params":{"InitialCondition":0}},', ...
  '{"id":"sc","type":"Scope","x":300,"y":100,"rotation":0,"params":{}}],', ...
  '"connections":[{"from":"c","fromPort":0,"to":"ig","toPort":0},', ...
  '{"from":"ig","fromPort":0,"to":"sc","toPort":0}]}'];
fid = fopen(model, 'wt');
fwrite(fid, json);
fclose(fid);
out = sim(model);
assert_isequal(numel(out.tout), 11);
out = sim(model, 'OutputOption', 'RefineOutputTimes', 'Refine', 4);
assert_isequal(numel(out.tout), 41);
assert_isapprox(out.tout(:), (0:0.025:1)', 1e-12);
out = sim(model, 'OutputOption', 'SpecifiedOutputTimes', 'OutputTimes', [0.25 0.5 0.75]);
assert_isapprox(out.tout(:), [0; 0.25; 0.5; 0.75], 1e-12);
msg = '';
try
  sim(model, 'Refine', 0);
catch e
  msg = e.message;
end
assert_istrue(contains(msg, 'refine'));
rmfile(model);
%=============================================================================
evalin('base', 'clear(''ycfk'')');
%=============================================================================
