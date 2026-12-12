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
% PID1dof against analytic references: the P term alone, the PI step response
% (closed form, under a solver and in each discrete method), the filtered
% derivative of a ramp, the parallel and ideal forms, a discrete PID at 10 ms
% in a subsystem of a 1 ms model (the instants of the reference), the
% feedthrough of a Forward Euler integrator, the output limits, clamping and
% back-calculation, the parameter errors, the former pid block (refused) and
% the generated code against the simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('PID1dof');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
pid = @(params) blk('b', 'PID1dof', 1, 1, params);
n = (0:10)';
t = 0.1 * n;
ramp = blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0));
one = blk('c', 'Constant', 0, 1, struct('Value', 1));
% +1 up to 0.75 s, -1 from then on (samples 8, 9 and 10).
flip = blk('c', 'Step', 0, 1, struct('Time', 0.75, 'Before', 1, 'After', -1));
fromRamp = {cn('r', 'b', 0, 0)};
fromC = {cn('c', 'b', 0, 0)};
%=============================================================================
% P only: the controller keeps the P term, I and D are ignored.
d = nflow_blocks_block_diagram({ramp, pid(struct('Controller', 'P', 'P', 3, 'I', 5, 'D', 2))}, fromRamp, 'b', 1, 'nb_pid_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 3 * t, 1e-12);
%=============================================================================
% PI step response: y = P + I t, exact under ode4.
pi23 = struct('Controller', 'PI', 'P', 2, 'I', 3);
d = nflow_blocks_block_diagram({one, pid(pi23)}, fromC, 'b', 1, 'nb_pid_y');
d.solver = 'ode4';
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 + 3 * t, 1e-9);
% With the initial condition of the integrator.
params = pi23;
params.InitialConditionForIntegrator = 0.5;
d.blocks{2} = pid(params);
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2.5 + 3 * t, 1e-9);
% Continuous-time with no solver: Backward Euler at the base step.
d = nflow_blocks_block_diagram({one, pid(pi23)}, fromC, 'b', 1, 'nb_pid_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 + 0.3 * (n + 1), 1e-12);
% Discrete-time at the inherited base step, each integrator method.
methods = {'Forward Euler', 2 + 0.3 * n; ...
           'Backward Euler', 2 + 0.3 * (n + 1); ...
           'Trapezoidal', 2 + 0.3 * n + 0.15};
for k = 1:size(methods, 1)
  params = pi23;
  params.TimeDomain = 'Discrete-time';
  params.IntegratorMethod = methods{k, 1};
  d = nflow_blocks_block_diagram({one, pid(params)}, fromC, 'b', 1, 'nb_pid_y');
  [v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), methods{k, 2}, 1e-12);
end
%=============================================================================
% Filtered derivative of a ramp (PD, N = 10): y = P t + D (1 - exp(-N t)).
d = nflow_blocks_block_diagram({ramp, pid(struct('Controller', 'PD', 'P', 2, 'D', 0.5, 'N', 10))}, fromRamp, 'b', 1, 'nb_pid_y');
d.solver = 'ode4';
d.sampleTime = 0.01;
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
tf = 0.01 * (0:100)';
assert_isapprox(v{1}(:), 2 * tf + 0.5 * (1 - exp(-10 * tf)), 1e-6, 1e-6);
%=============================================================================
% Ideal form P (1 + I/s + D N/(1 + N/s)) = parallel form with P I and P D.
ideal = struct('Form', 'Ideal', 'P', 2, 'I', 1.5, 'D', 0.4, 'N', 10);
parallel = struct('Form', 'Parallel', 'P', 2, 'I', 3, 'D', 0.8, 'N', 10);
for solver = {'ode4', 'discrete'}
  for domain = {'Continuous-time', 'Discrete-time'}
    ideal.TimeDomain = domain{1};
    parallel.TimeDomain = domain{1};
    ideal.IntegratorMethod = 'Trapezoidal';
    parallel.IntegratorMethod = 'Trapezoidal';
    d = nflow_blocks_block_diagram({ramp, pid(ideal)}, fromRamp, 'b', 1, 'nb_pid_y');
    d.solver = solver{1};
    [vi, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
    assert_isequal(r.status, 'done');
    d.blocks{2} = pid(parallel);
    [vp, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
    assert_isequal(r.status, 'done');
    assert_isapprox(vi{1}(:), vp{1}(:), 1e-10, 1e-10);
  end
end
%=============================================================================
% A discrete PID at 10 ms inside a subsystem of a 1 ms model: it runs on its
% own instants t_k = 0.01 k and holds its output in between. Reference, Forward
% Euler integrator and filter on e_k = t_k:
%   d_k = N (D e_k - x_F(k)),  y_k = P e_k + x_I(k) + d_k,
%   x_I(k+1) = x_I(k) + Ts I e_k,  x_F(k+1) = x_F(k) + Ts d_k.
P = 1;
I = 2;
D = 0.05;
N = 50;
Ts = 0.01;
inner = struct();
inner.blocks = {blk('in1', 'Inport', 0, 1, struct('Port', 1)), ...
    blk('b', 'PID1dof', 1, 1, struct('TimeDomain', 'Discrete-time', 'SampleTime', Ts, ...
    'P', P, 'I', I, 'D', D, 'N', N)), ...
    blk('out1', 'Outport', 1, 0, struct('Port', 1))};
inner.connections = {cn('in1', 'b', 0, 0), cn('b', 'out1', 0, 0)};
dSub = nflow_blocks_block_diagram({ramp, blk('s', 'SubSystem', 1, 1, struct('subsystem', inner))}, ...
    {cn('r', 's', 0, 0)}, 's', 1, 'nb_pid_y');
dSub.sampleTime = 0.001;
dSub.duration = 0.1;
[v, r] = nflow_blocks_run_diagram(dSub, 'nb_pid_y1');
assert_isequal(r.status, 'done');
yk = zeros(11, 1);
xIk = zeros(11, 1);
xI = 0;
xF = 0;
for k = 0:10
  e = Ts * k;
  dk = N * (D * e - xF);
  yk(k + 1) = P * e + xI + dk;
  xIk(k + 1) = xI;
  xI = xI + Ts * I * e;
  xF = xF + Ts * dk;
end
held = yk(floor((0:100)' / 10) + 1);
assert_isequal(numel(v{1}), 101);
assert_isapprox(v{1}(:), held, 1e-12, 1e-12);
% The integral term alone in closed form: x_I(k) = I Ts^2 k (k - 1) / 2.
kk = (0:10)';
assert_isapprox(xIk, I * Ts^2 * kk .* (kk - 1) / 2, 1e-15);
%=============================================================================
% A Forward Euler integrator has no feedthrough: it closes a loop without a
% delay. y(k+1) = y(k) + Ts (1 - y(k)), y = 1 - 0.9^k.
loop = {one, blk('e', 'Sum', 2, 1, struct('Inputs', '+-')), ...
    pid(struct('Controller', 'I', 'I', 1, 'TimeDomain', 'Discrete-time'))};
d = nflow_blocks_block_diagram(loop, {cn('c', 'e', 0, 0), cn('b', 'e', 0, 1), cn('e', 'b', 0, 0)}, 'b', 1, 'nb_pid_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 1 - 0.9 .^ n, 1e-12);
%=============================================================================
% Output limits (no anti-windup): y = min(2 t, 0.6), and max(-2 t, -0.6); the
% LimitOutput checkbox takes true, 'on' or 1, and false leaves y unbounded.
for on = {true, 'on', 1}
  params = struct('Controller', 'P', 'P', 2, 'LimitOutput', on{1}, ...
      'UpperSaturationLimit', 0.6, 'LowerSaturationLimit', -0.6);
  d = nflow_blocks_block_diagram({ramp, pid(params)}, fromRamp, 'b', 1, 'nb_pid_y');
  [v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), min(2 * t, 0.6), 1e-12);
  d.blocks{1}.params.slope = -1;
  [v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), max(-2 * t, -0.6), 1e-12);
end
params.LimitOutput = false;
d = nflow_blocks_block_diagram({ramp, pid(params)}, fromRamp, 'b', 1, 'nb_pid_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 * t, 1e-12);
%=============================================================================
% Anti-windup on an I controller (I = 1, limits +-0.5, base step 0.1, no
% solver: Backward Euler) whose input turns from +1 to -1 at 0.8 s.
iSat = struct('Controller', 'I', 'I', 1, 'LimitOutput', true, ...
    'UpperSaturationLimit', 0.5, 'LowerSaturationLimit', -0.5);
% none: the integral winds up to 0.8 and the output stays at 0.5.
params = iSat;
params.AntiWindupMode = 'none';
d = nflow_blocks_block_diagram({flip, pid(params)}, fromC, 'b', 1, 'nb_pid_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [0.1; 0.2; 0.3; 0.4; 0.5; 0.5; 0.5; 0.5; 0.5; 0.5; 0.5], 1e-12);
% clamping: the integral stops at 0.5 and the output leaves the limit at once.
params.AntiWindupMode = 'clamping';
d.blocks{2} = pid(params);
[v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [0.1; 0.2; 0.3; 0.4; 0.5; 0.5; 0.5; 0.5; 0.4; 0.3; 0.2], 1e-12);
% back-calculation (Kb = 2), discrete-time Forward and Backward Euler, against
% the difference equations: with c the method coefficient (0 or Ts),
%   y0 = x + c v,  v = e + Kb (ysat - y0)  (solved for y0),  x <- x + Ts v.
e = [ones(8, 1); -ones(3, 1)];
for m = {'Forward Euler', 0; 'Backward Euler', 0.1}'
  params = iSat;
  params.AntiWindupMode = 'back-calculation';
  params.Kb = 2;
  params.TimeDomain = 'Discrete-time';
  params.IntegratorMethod = m{1};
  c = m{2};
  d = nflow_blocks_block_diagram({flip, pid(params)}, fromC, 'b', 1, 'nb_pid_y');
  [v, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
  assert_isequal(r.status, 'done');
  x = 0;
  ref = zeros(11, 1);
  for k = 1:11
    y0 = x + c * e(k);
    ys = min(max(y0, -0.5), 0.5);
    if ys ~= y0
      y0 = (y0 + c * 2 * ys) / (1 + c * 2);
      vk = e(k) + 2 * (ys - y0);
    else
      vk = e(k);
    end
    ref(k) = ys;
    x = x + 0.1 * vk;
  end
  assert_isapprox(v{1}(:), ref, 1e-12);
  % Unlike no anti-windup, the output leaves the limit after the flip.
  assert_istrue(ref(end) < 0.5);
end
%=============================================================================
% Unsupported values are errors (INIT), never read as something else.
bad = {struct('Controller', 'PIDF'), ...
       struct('Form', 'Standard'), ...
       struct('TimeDomain', 'Hybrid'), ...
       struct('IntegratorMethod', 'Euler'), ...
       struct('FilterMethod', 'RK4'), ...
       struct('AntiWindupMode', 'conditional'), ...
       struct('N', -1), ...
       struct('P', 'inf'), ...
       struct('Kb', 'inf'), ...
       struct('LimitOutput', 'maybe'), ...
       struct('LimitOutput', true, 'UpperSaturationLimit', 0, 'LowerSaturationLimit', 1), ...
       struct('TimeDomain', 'Discrete-time', 'SampleTime', 0), ...
       struct('TimeDomain', 'Discrete-time', 'SampleTime', -2), ...
       struct('TimeDomain', 'Discrete-time', 'IntegratorMethod', 'Backward Euler', ...
              'LimitOutput', true, 'UpperSaturationLimit', 1, 'AntiWindupMode', 'back-calculation', 'Kb', -20)};
for k = 1:numel(bad)
  d = nflow_blocks_block_diagram({one, pid(bad{k})}, fromC, 'b', 1, 'nb_pid_y');
  [~, r] = nflow_blocks_run_diagram(d, 'nb_pid_y1');
  assert_isequal(r.status, 'error');
end
%=============================================================================
% The former pid block is not converted: its type name gives the new one, and
% an nflow-2 document is no longer read.
legacy = struct('sampleTime', 0.1, 'duration', 1, 'solver', 'discrete');
legacy.blocks = {one, blk('a', 'pid', 1, 1, struct('D', 1, 'UpperSaturationLimit', 2)), ...
    blk('w', 'ToWorkspace', 1, 0, struct('VariableName', 'nb_pid_legacy'))};
legacy.connections = {cn('c', 'a', 0, 0), cn('a', 'w', 0, 0)};
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(legacy)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'was renamed to ''PID1dof'''));
legacy.format = 'nflow-2';
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(legacy)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'Format ''nflow-2'' is no longer read'));
% A PID1dof without P, I and N takes the defaults of the standard (1, 1, 100).
current = rmfield(legacy, 'format');
current.blocks{2} = blk('a', 'PID1dof', 1, 1, struct('D', 1));
m = jsondecode(nelson.nflow.internal.migrateFormat(jsonencode(current)));
blocks = m.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
assert_isequal(fieldnames(blocks{2}.params), {'D'});
%=============================================================================
% Generated code: no #error for the supported configurations, #error for an
% unsupported one.
f = nflow_blocks_write_json(dSub);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(isempty(strfind(src, '#error')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(src, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
dBad = nflow_blocks_block_diagram({one, pid(struct('AntiWindupMode', 'conditional'))}, fromC, 'b', 1, 'nb_pid_y');
f = nflow_blocks_write_json(dBad);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, '#error')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(~isempty(strfind(src, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
dAw = nflow_blocks_block_diagram({flip, pid(params)}, fromC, 'b', 1, 'nb_pid_y');
dClamp = nflow_blocks_block_diagram({flip, pid(setfield(iSat, 'AntiWindupMode', 'clamping'))}, fromC, 'b', 1, 'nb_pid_y');
dIdeal = nflow_blocks_block_diagram({ramp, pid(setfield(ideal, 'TimeDomain', 'Discrete-time'))}, fromRamp, 'b', 1, 'nb_pid_y');
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dSub, 'nb_pid_num1', lang{1}, {'y1'}, {'nb_pid_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dAw, 'nb_pid_num2', lang{1}, {'y1'}, {'nb_pid_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dClamp, 'nb_pid_num3', lang{1}, {'y1'}, {'nb_pid_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dIdeal, 'nb_pid_num4', lang{1}, {'y1'}, {'nb_pid_y1'}, 1e-9, 1e-9);
  end
end
%=============================================================================
