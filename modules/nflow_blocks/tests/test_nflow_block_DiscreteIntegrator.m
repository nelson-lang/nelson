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
% <--WEIGHT 64-->
% <--TIMEOUT 600-->
%=============================================================================
% DiscreteIntegrator: every integration and accumulation method against its
% analytic output, the limits and the saturation port, the state port, each
% reset mode, the external initial condition, the forward Euler equivalence
% with Gain + Sum + UnitDelay, the parameter errors, and the generated code
% against the simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('DiscreteIntegrator');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
n = (0:10)';
constant2 = blk('c', 'Constant', 0, 1, struct('Value', 2));
ramp = blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0));
% The reset line: 1 on the samples 5, 6 and 7, 0 elsewhere.
pulse = {blk('sa', 'Step', 0, 1, struct('Time', 0.45)), blk('sb', 'Step', 0, 1, struct('Time', 0.75)), ...
    blk('p', 'Sum', 2, 1, struct('Inputs', '+-'))};
pulseWires = {cn('sa', 'p', 0, 0), cn('sb', 'p', 0, 1)};
dti = @(params, nin, nout) blk('b', 'DiscreteIntegrator', nin, nout, params);
%=============================================================================
% Constant input 2, K = 1, T = 0.1 (h = 0.2) and accumulation (h = 2).
methods = {'Integration: Forward Euler', 0.2 * n; ...
           'Integration: Backward Euler', 0.2 * (n + 1); ...
           'Integration: Trapezoidal', 0.2 * n + 0.1; ...
           'Accumulation: Forward Euler', 2 * n; ...
           'Accumulation: Backward Euler', 2 * (n + 1); ...
           'Accumulation: Trapezoidal', 2 * n + 1};
for k = 1:size(methods, 1)
  params = struct('IntegratorMethod', methods{k, 1}, 'SampleTime', 0.1);
  d = nflow_blocks_block_diagram({constant2, dti(params, 1, 1)}, {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
  [v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), methods{k, 2}, 1e-9);
end
%=============================================================================
% Ramp input u = t: the trapezoidal rule is exact (t^2 / 2).
rampMethods = {'Integration: Forward Euler', 0.01 * n .* (n - 1) / 2; ...
               'Integration: Backward Euler', 0.01 * n .* (n + 1) / 2; ...
               'Integration: Trapezoidal', 0.005 * n .^ 2};
for k = 1:size(rampMethods, 1)
  params = struct('IntegratorMethod', rampMethods{k, 1}, 'SampleTime', 0.1);
  d = nflow_blocks_block_diagram({ramp, dti(params, 1, 1)}, {cn('r', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
  [v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), rampMethods{k, 2}, 1e-9);
end
%=============================================================================
% gainval and the initial condition.
params = struct('gainval', 3, 'InitialCondition', -1, 'SampleTime', 0.1);
d = nflow_blocks_block_diagram({constant2, dti(params, 1, 1)}, {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), -1 + 0.6 * n, 1e-9);
%=============================================================================
% The default SampleTime (1 s) on a 0.1 s base step: the output is held
% between hits.
d = nflow_blocks_block_diagram({constant2, dti(struct(), 1, 1)}, {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
d.duration = 3;
[v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
assert_isequal(r.status, 'done');
tt = (0:30)' * 0.1;
assert_isapprox(v{1}(:), 2 * floor(tt + 1e-9), 1e-9);
%=============================================================================
% Vector input and per-element initial condition.
params = struct('InitialCondition', [1 2], 'SampleTime', 0.1);
dVector = nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', [1 2])), dti(params, 1, 1)}, ...
    {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(dVector, 'nb_dti_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}, [1 + 0.1 * n, 2 + 0.2 * n], 1e-9);
%=============================================================================
% Limits and the saturation port.
params = struct('LimitOutput', true, 'UpperSaturationLimit', 0.5, 'ShowSaturationPort', true, 'SampleTime', 0.1);
dLimit = nflow_blocks_block_diagram({constant2, dti(params, 1, 2)}, {cn('c', 'b', 0, 0)}, 'b', 2, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(dLimit, {'nb_dti_y1', 'nb_dti_y2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), min(0.2 * n, 0.5), 1e-9);
assert_isapprox(v{2}(:), double(n >= 3), 1e-12);
params = struct('LimitOutput', true, 'LowerSaturationLimit', -0.3, 'ShowSaturationPort', true, 'SampleTime', 0.1);
d = nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', -2)), dti(params, 1, 2)}, ...
    {cn('c', 'b', 0, 0)}, 'b', 2, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(d, {'nb_dti_y1', 'nb_dti_y2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), max(-0.2 * n, -0.3), 1e-9);
assert_isapprox(v{2}(:), -double(n >= 2), 1e-12);
%=============================================================================
% The state port: x(n), the output of backward Euler is one step ahead.
params = struct('IntegratorMethod', 'Integration: Backward Euler', 'ShowStatePort', true, 'SampleTime', 0.1);
d = nflow_blocks_block_diagram({constant2, dti(params, 1, 2)}, {cn('c', 'b', 0, 0)}, 'b', 2, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(d, {'nb_dti_y1', 'nb_dti_y2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 0.2 * (n + 1), 1e-9);
assert_isapprox(v{2}(:), 0.2 * n, 1e-9);
%=============================================================================
% Reset modes (reset line 1 on the samples 5..7).
resets = {'rising', 'Integration: Forward Euler', [0.2 * n(1:5); 0.2 * (n(6:end) - 5)]; ...
          'falling', 'Integration: Forward Euler', [0.2 * n(1:8); 0.2 * (n(9:end) - 8)]; ...
          'either', 'Integration: Forward Euler', [0.2 * n(1:5); 0; 0.2; 0.4; 0; 0.2; 0.4]; ...
          'level', 'Integration: Backward Euler', [0.2 * (n(1:5) + 1); 0; 0; 0; 0.2; 0.4; 0.6]; ...
          'sampled level', 'Integration: Backward Euler', [0.2 * (n(1:5) + 1); 0.2; 0.2; 0.2; 0.4; 0.6; 0.8]};
dReset = {};
for k = 1:size(resets, 1)
  params = struct('IntegratorMethod', resets{k, 2}, 'ExternalReset', resets{k, 1}, 'SampleTime', 0.1);
  d = nflow_blocks_block_diagram([pulse, {constant2, dti(params, 2, 1)}], ...
      [pulseWires, {cn('c', 'b', 0, 0), cn('p', 'b', 0, 1)}], 'b', 1, 'nb_dti_y');
  dReset{k} = d;
  [v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), resets{k, 3}, 1e-9);
end
%=============================================================================
% External initial condition (port after the reset port).
params = struct('InitialConditionSource', 'external', 'SampleTime', 0.1);
d = nflow_blocks_block_diagram({constant2, blk('x0', 'Constant', 0, 1, struct('Value', 5)), dti(params, 2, 1)}, ...
    {cn('c', 'b', 0, 0), cn('x0', 'b', 0, 1)}, 'b', 1, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 5 + 0.2 * n, 1e-9);
params = struct('InitialConditionSource', 'external', 'ExternalReset', 'rising', 'SampleTime', 0.1);
dExternal = nflow_blocks_block_diagram([pulse, {constant2, blk('x0', 'Constant', 0, 1, struct('Value', 5)), dti(params, 3, 1)}], ...
    [pulseWires, {cn('c', 'b', 0, 0), cn('p', 'b', 0, 1), cn('x0', 'b', 0, 2)}], 'b', 1, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(dExternal, 'nb_dti_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [5 + 0.2 * n(1:5); 5 + 0.2 * (n(6:end) - 5)], 1e-9);
%=============================================================================
% Forward Euler is Gain(K*T) + Sum + UnitDelay: y(n+1) = y(n) + K*T*u(n).
params = struct('gainval', 2, 'InitialCondition', 0.5, 'SampleTime', 0.1);
d = nflow_blocks_block_diagram({ramp, dti(params, 1, 1)}, {cn('r', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
assert_isequal(r.status, 'done');
blocks = {ramp, blk('g', 'Gain', 1, 1, struct('Gain', 0.2)), blk('s', 'Sum', 2, 1, struct('Inputs', '++')), ...
    blk('ud', 'UnitDelay', 1, 1, struct('InitialCondition', 0.5))};
wires = {cn('r', 'g', 0, 0), cn('g', 's', 0, 0), cn('ud', 's', 0, 1), cn('s', 'ud', 0, 0)};
dRef = nflow_blocks_block_diagram(blocks, wires, 'ud', 1, 'nb_dti_ref');
[vRef, r] = nflow_blocks_run_diagram(dRef, 'nb_dti_ref1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), vRef{1}(:), 1e-12);
%=============================================================================
% Parameter errors are reported, never ignored.
bad = {struct('IntegratorMethod', 'Integration: Runge'), ...
       struct('ExternalReset', 'Rising'), ...
       struct('LimitOutput', true, 'UpperSaturationLimit', -1, 'LowerSaturationLimit', 1), ...
       struct('InitialCondition', [1 2 3]), ...
       struct('ShowStatePort', 'maybe'), ...
       struct('SampleTime', 'inf')};
for k = 1:numel(bad)
  d = nflow_blocks_block_diagram({constant2, dti(bad{k}, 1, 1)}, {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
  [~, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
  assert_isequal(r.status, 'error');
end
% An accumulation method accepts an infinite SampleTime (one hit).
params = struct('IntegratorMethod', 'Accumulation: Forward Euler', 'SampleTime', 'inf');
d = nflow_blocks_block_diagram({constant2, dti(params, 1, 1)}, {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_dti_y');
[v, r] = nflow_blocks_run_diagram(d, 'nb_dti_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), zeros(11, 1), 1e-12);
%=============================================================================
% Generated code.
f = nflow_blocks_write_json(dLimit);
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
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dLimit, 'nb_dti_num1', lang{1}, {'y1', 'y2'}, {'nb_dti_y1', 'nb_dti_y2'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dExternal, 'nb_dti_num2', lang{1}, {'y1'}, {'nb_dti_y1'}, 1e-9, 1e-9);
    for k = 1:numel(dReset)
      nflow_codegen_check_numeric(dReset{k}, sprintf('nb_dti_num_r%d', k), lang{1}, {'y1'}, {'nb_dti_y1'}, 1e-9, 1e-9);
    end
  end
end
%=============================================================================
