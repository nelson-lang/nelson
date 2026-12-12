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
% Delay: the default behaviour, the initial condition (scalar and per
% element), each external reset mode, the enable port, the delay length and
% initial condition input ports, the parameter errors, and the generated code
% against the simulator when a toolchain is present.
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('Delay');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
n = (0:10)';
u = 0.1 * n; % the ramp input
ramp = blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0));
% The control line: 1 on the samples 5, 6 and 7, 0 elsewhere.
pulse = {blk('sa', 'Step', 0, 1, struct('Time', 0.45)), blk('sb', 'Step', 0, 1, struct('Time', 0.75)), ...
    blk('p', 'Sum', 2, 1, struct('Inputs', '+-'))};
pulseWires = {cn('sa', 'p', 0, 0), cn('sb', 'p', 0, 1)};
delay = @(params, nin) blk('b', 'Delay', nin, 1, params);
% y(n) = u(n - D), the initial condition ic before.
delayed = @(D, ic) [ic * ones(D, 1); u(1:end - D)];
%=============================================================================
% Defaults: unchanged behaviour (the initial condition is 0).
dDefault = nflow_blocks_block_diagram({ramp, delay(struct('DelayLength', 3, 'SampleTime', 0.1), 1)}, ...
    {cn('r', 'b', 0, 0)}, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dDefault, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), delayed(3, 0), 1e-12);
%=============================================================================
% Initial condition: scalar, then one value per element.
dIC = nflow_blocks_block_diagram({ramp, delay(struct('DelayLength', 3, 'InitialCondition', 7, 'SampleTime', 0.1), 1)}, ...
    {cn('r', 'b', 0, 0)}, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dIC, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), delayed(3, 7), 1e-12);
dVector = nflow_blocks_block_diagram({blk('c', 'Constant', 0, 1, struct('Value', [3 4])), ...
    delay(struct('DelayLength', 2, 'InitialCondition', [1 2], 'SampleTime', 0.1), 1)}, ...
    {cn('c', 'b', 0, 0)}, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dVector, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}, [repmat([1 2], 2, 1); repmat([3 4], 9, 1)], 1e-12);
%=============================================================================
% External reset (DelayLength 2, initial condition -1, reset line 1 on 5..7).
resets = {'Rising', [-1; -1; u(1:3); -1; -1; u(6:9)]; ...
          'Falling', [-1; -1; u(1:6); -1; -1; u(9)]; ...
          'Either', [-1; -1; u(1:3); -1; -1; u(6); -1; -1; u(9)]; ...
          'Level', [-1; -1; u(1:3); -1; -1; -1; -1; -1; u(9)]; ...
          'Level hold', [-1; -1; u(1:3); -1; -1; -1; -1; u(8); u(9)]};
dReset = {};
for k = 1:size(resets, 1)
  params = struct('DelayLength', 2, 'InitialCondition', -1, 'ExternalReset', resets{k, 1}, 'SampleTime', 0.1);
  d = nflow_blocks_block_diagram([pulse, {ramp, delay(params, 2)}], ...
      [pulseWires, {cn('r', 'b', 0, 0), cn('p', 'b', 0, 1)}], 'b', 1, 'nb_del_y');
  dReset{k} = d;
  [v, r] = nflow_blocks_run_diagram(d, 'nb_del_y1');
  assert_isequal(r.status, 'done');
  assert_isapprox(v{1}(:), resets{k, 2}, 1e-12);
end
%=============================================================================
% Enable port: disabled on the samples 5..7, the output and the buffer hold.
params = struct('DelayLength', 2, 'ShowEnablePort', true, 'SampleTime', 0.1);
blocks = [pulse, {blk('one', 'Constant', 0, 1, struct('Value', 1)), blk('en', 'Sum', 2, 1, struct('Inputs', '+-')), ramp, delay(params, 2)}];
wires = [pulseWires, {cn('one', 'en', 0, 0), cn('p', 'en', 0, 1), cn('r', 'b', 0, 0), cn('en', 'b', 0, 1)}];
dEnable = nflow_blocks_block_diagram(blocks, wires, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dEnable, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [0; 0; u(1:3); u(3); u(3); u(3); u(4); u(5); u(9)], 1e-12);
%=============================================================================
% Delay length from an input port: 1 before the sample 5, then 3.
params = struct('DelayLengthSource', 'Input port', 'DelayLengthUpperLimit', 5, 'SampleTime', 0.1);
blocks = {ramp, blk('sa', 'Step', 0, 1, struct('Time', 0.45, 'Before', 1, 'After', 3)), delay(params, 2)};
dLength = nflow_blocks_block_diagram(blocks, {cn('r', 'b', 0, 0), cn('sa', 'b', 0, 1)}, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dLength, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [0; u(1:4); u(3:8)], 1e-12);
% Above the upper limit the length is clipped to it.
d = dLength;
d.blocks{2}.params.After = 9;
[v, r] = nflow_blocks_run_diagram(d, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), [0; u(1:4); u(1:6)], 1e-12);
% A length below 1 stops the simulation.
d = dLength;
d.blocks{2}.params.After = 0;
[~, r] = nflow_blocks_run_diagram(d, 'nb_del_y1');
assert_isequal(r.status, 'error');
%=============================================================================
% Initial condition from an input port (read at the first hit).
params = struct('DelayLength', 2, 'InitialConditionSource', 'Input port', 'SampleTime', 0.1);
blocks = {ramp, blk('x0', 'Constant', 0, 1, struct('Value', 9)), delay(params, 2)};
dX0 = nflow_blocks_block_diagram(blocks, {cn('r', 'b', 0, 0), cn('x0', 'b', 0, 1)}, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dX0, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), delayed(2, 9), 1e-12);
%=============================================================================
% All the ports at once: u, d, enable, reset, x0.
params = struct('DelayLengthSource', 'Input port', 'InitialConditionSource', 'Input port', ...
    'ExternalReset', 'Rising', 'ShowEnablePort', true, 'SampleTime', 0.1);
blocks = [pulse, {ramp, blk('two', 'Constant', 0, 1, struct('Value', 2)), blk('one', 'Constant', 0, 1, struct('Value', 1)), ...
    blk('x0', 'Constant', 0, 1, struct('Value', -1)), delay(params, 5)}];
wires = [pulseWires, {cn('r', 'b', 0, 0), cn('two', 'b', 0, 1), cn('one', 'b', 0, 2), cn('p', 'b', 0, 3), cn('x0', 'b', 0, 4)}];
dAll = nflow_blocks_block_diagram(blocks, wires, 'b', 1, 'nb_del_y');
[v, r] = nflow_blocks_run_diagram(dAll, 'nb_del_y1');
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), resets{1, 2}, 1e-12);
%=============================================================================
% Parameter errors are reported, never ignored.
bad = {struct('ExternalReset', 'rising'), struct('DelayLengthSource', 'Port'), ...
       struct('InitialConditionSource', 'external'), struct('ShowEnablePort', 'maybe'), ...
       struct('InitialCondition', [1 2 3])};
for k = 1:numel(bad)
  params = bad{k};
  params.SampleTime = 0.1;
  d = nflow_blocks_block_diagram({ramp, delay(params, 1)}, {cn('r', 'b', 0, 0)}, 'b', 1, 'nb_del_y');
  [~, r] = nflow_blocks_run_diagram(d, 'nb_del_y1');
  assert_isequal(r.status, 'error');
end
%=============================================================================
% Generated code: the default delay keeps its historical text.
f = nflow_blocks_write_json(dDefault);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'i++) s->ddelay_buf_b[i] = 0.0;')));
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
    nflow_codegen_check_numeric(dIC, 'nb_del_num1', lang{1}, {'y1'}, {'nb_del_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dEnable, 'nb_del_num2', lang{1}, {'y1'}, {'nb_del_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dLength, 'nb_del_num3', lang{1}, {'y1'}, {'nb_del_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dX0, 'nb_del_num4', lang{1}, {'y1'}, {'nb_del_y1'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dAll, 'nb_del_num5', lang{1}, {'y1'}, {'nb_del_y1'}, 1e-9, 1e-9);
    for k = 1:numel(dReset)
      nflow_codegen_check_numeric(dReset{k}, sprintf('nb_del_num_r%d', k), lang{1}, {'y1'}, {'nb_del_y1'}, 1e-9, 1e-9);
    end
  end
end
%=============================================================================
