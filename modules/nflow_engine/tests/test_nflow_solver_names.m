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
% L11: solver names of the de facto standard. ode2 (Heun), ode3
% (Bogacki-Shampine), ode5 (Dormand-Prince), ode8 (Dormand-Prince 8(7)) and
% ode1be (backward Euler) are fixed-step steppers with their order of
% accuracy, ode23 a variable-step Bogacki-Shampine 3(2) with error control,
% ode23s (Rosenbrock), ode23t (trapezoidal) and ode23tb (TR-BDF2) variable-step
% implicit one-step solvers, VariableStepDiscrete steps from sample hit to
% sample hit. The other standard names run the closest NFlow solver and the
% run reports a 'solverSubstituted' warning, never silently.
%=============================================================================
% x' = -x, x(0) = 1 (decay), or x'' = -w^2 x, x(0) = 1 (harmonic oscillator).
mkDecay = @(solver, dt) struct('blocks', {{ ...
  struct('id', 'i1', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 1)), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, ...
    'params', struct('Gain', -1)), ...
  struct('id', 'wS', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ysn', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))}}, ...
  'connections', {{ ...
    struct('from', 'i1', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'i1', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'i1', 'to', 'wS', 'fromIndex', 0, 'toIndex', 0)}}, ...
  'sampleTime', dt, 'duration', 2, 'runtime', 2, ...
  'solver', solver, 'variables', struct());
w = 2 * pi;
mkOsc = @(solver) struct('blocks', {{ ...
  struct('id', 'i1', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 1)), ...
  struct('id', 'i2', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InitialCondition', 0)), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, ...
    'params', struct('Gain', -w * w)), ...
  struct('id', 'wS', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ysn', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))}}, ...
  'connections', {{ ...
    struct('from', 'i2', 'to', 'i1', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'i1', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'i2', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'i1', 'to', 'wS', 'fromIndex', 0, 'toIndex', 0)}}, ...
  'sampleTime', 0.2, 'duration', 3, 'runtime', 3, ...
  'solver', solver, 'variables', struct());
%=============================================================================
function [y, r] = runModel(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  assert_isequal(r.status, 'done');
  y = evalin('base', 'ysn');
  y = y(:);
end
%=============================================================================
% Fixed-step steppers: the error at t = 2 of x' = -x shrinks as h^p.
orders = struct('ode1', 1, 'ode2', 2, 'ode3', 3, 'ode4', 4, 'ode5', 5, 'ode1be', 1);
names = fieldnames(orders);
for k = 1:numel(names)
  s = names{k};
  e = zeros(1, 2);
  hs = [0.2, 0.1];
  for j = 1:2
    y = runModel(mkDecay(s, hs(j)));
    e(j) = abs(y(end) - exp(-2));
  end
  p = log2(e(1) / e(2));
  assert_istrue(abs(p - orders.(s)) < 0.3);
end
% A higher order is more accurate on the same step.
y3 = runModel(mkDecay('ode3', 0.1));
y5 = runModel(mkDecay('ode5', 0.1));
y2 = runModel(mkDecay('ode2', 0.1));
assert_istrue(abs(y5(end) - exp(-2)) < abs(y3(end) - exp(-2)));
assert_istrue(abs(y3(end) - exp(-2)) < abs(y2(end) - exp(-2)));
%=============================================================================
% ode23: variable step with error control. On a coarse communication step it
% follows cos(w t) closely, and a tighter tolerance gives a smaller error.
t = (0:0.2:3)';
d = mkOsc('ode23');
y23 = runModel(d);
err23 = max(abs(y23 - cos(w * t)));
assert_istrue(err23 < 1e-3);
d.relTol = 1e-3;
d.absTol = 1e-5;
yLoose = runModel(d);
errLoose = max(abs(yLoose - cos(w * t)));
assert_istrue(err23 < errLoose);
% ode2 on the same coarse step is far off: ode23 really adapts its step.
y2c = runModel(mkOsc('ode2'));
assert_istrue(max(abs(y2c - cos(w * t))) > 100 * err23);
% InitialStep and MinStep reach the variable-step stepper.
d = mkOsc('ode23');
d.initialStep = 1e-4;
yInit = runModel(d);
assert_istrue(max(abs(yInit - cos(w * t))) < 1e-3);
d = mkOsc('ode45');
d.relTol = 1e-12;
d.absTol = 1e-14;
d.minStep = 0.1;
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'MinStep'));
%=============================================================================
% ode8: an 8th-order fixed step, far more accurate than ode5 on one step.
y8 = runModel(mkDecay('ode8', 0.2));
y5c = runModel(mkDecay('ode5', 0.2));
assert_istrue(abs(y8(end) - exp(-2)) < 1e-9);
assert_istrue(abs(y8(end) - exp(-2)) < 1e-3 * abs(y5c(end) - exp(-2)));
% The native implicit solvers run as named (no warning) and follow cos(w t).
for s = {'ode23s', 'ode23t', 'ode23tb'}
  d = mkOsc(s{1});
  d.relTol = 1e-6;
  d.absTol = 1e-9;
  [yImp, rImp] = runModel(d);
  assert_istrue(~isfield(rImp, 'warnings'));
  assert_istrue(max(abs(yImp - cos(w * t))) < 1e-3);
end
for s = {'ode8', 'ode1be'}
  [~, rFix] = runModel(mkDecay(s{1}, 0.1));
  assert_istrue(~isfield(rFix, 'warnings'));
end
%=============================================================================
% Substitutions: the run reports 'solverSubstituted' and gives exactly the
% result of the NFlow solver that runs it.
subst = {'ode113', 'cvodesAdams'; 'ode15s', 'cvodesBdf'; 'daessc', 'idas'};
for k = 1:size(subst, 1)
  [yStd, rStd] = runModel(mkOsc(subst{k, 1}));
  [yNf, rNf] = runModel(mkOsc(subst{k, 2}));
  assert_isequal(yStd, yNf);
  assert_istrue(isfield(rStd, 'warnings'));
  assert_isequal(rStd.warnings(1).code, 'solverSubstituted');
  assert_istrue(contains(rStd.warnings(1).message, ['''', subst{k, 1}, '''']));
  assert_istrue(contains(rStd.warnings(1).message, ['''', subst{k, 2}, '''']));
  assert_istrue(~isfield(rNf, 'warnings'));
end
% ode14x (fixed-step implicit extrapolation) runs as the fixed-step implicit
% ode1be.
[yStd, rStd] = runModel(mkDecay('ode14x', 0.1));
[yNf, rNf] = runModel(mkDecay('ode1be', 0.1));
assert_isequal(yStd, yNf);
assert_isequal(rStd.warnings(1).code, 'solverSubstituted');
assert_istrue(contains(rStd.warnings(1).message, '''ode1be'''));
assert_istrue(~isfield(rNf, 'warnings'));
% A same-method alias is no substitution.
[yFsd, rFsd] = runModel(mkDecay('FixedStepDiscrete', 0.1));
[yDis, rDis] = runModel(mkDecay('discrete', 0.1));
assert_isequal(yFsd, yDis);
assert_istrue(~isfield(rFsd, 'warnings'));
% VariableStepDiscrete runs natively (no substitution): on a single-rate model
% it gives the result of the discrete solver.
[yVsd, rVsd] = runModel(mkDecay('VariableStepDiscrete', 0.1));
assert_isequal(yVsd, yDis);
assert_istrue(~isfield(rVsd, 'warnings'));
% An unknown name is an error that lists the accepted names.
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(mkDecay('ode99', 0.1))));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'ode99'));
assert_istrue(contains(r.reason, 'ode15s'));
%=============================================================================
% ZeroCrossControl: checked, and 'DisableAll' still runs.
d = mkOsc('ode45');
d.zeroCrossControl = 'DisableAll';
yZc = runModel(d);
assert_istrue(max(abs(yZc - cos(w * t))) < 1e-3);
d.zeroCrossControl = 'Sometimes';
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'zeroCrossControl'));
%=============================================================================
evalin('base', 'clear(''ysn'')');
%=============================================================================
