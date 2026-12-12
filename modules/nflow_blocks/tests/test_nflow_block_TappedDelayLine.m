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
% TappedDelayLine: the N previous samples of a scalar input as a vector, in
% Oldest and Newest order, with and without the current sample, at its own
% sample time, the parameter errors, and the generated code against the
% simulator when a toolchain is present (the vector output is split by a
% Demux).
%=============================================================================
[hasC, hasRust] = nelson.nflow.internal.codegenSupport('TappedDelayLine');
assert_istrue(hasC);
assert_istrue(hasRust);
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
n = (0:10)';
u = 1 + 10 * 0.1 * n; % u(k) = 1 + k (Ramp of slope 10 plus 1), k = 0..10
% d(k, j) = u(k - j), vinit before the first sample.
past = @(j, vinit) [vinit * ones(j, 1); u(1:end - j)];
names = @(width) arrayfun(@(k) sprintf('nb_tdl_y%d', k), 1:width, 'UniformOutput', false);
%=============================================================================
% Defaults: N = 4, vinit = 0, Oldest, no current sample, base step.
dDefault = tdl_diagram(struct(), 4);
[v, r] = nflow_blocks_run_diagram(dDefault, names(4));
assert_isequal(r.status, 'done');
assert_isapprox([v{:}], [past(4, 0), past(3, 0), past(2, 0), past(1, 0)], 1e-12);
%=============================================================================
% Newest first, with the current sample, vinit = -1.
dNewest = tdl_diagram(struct('NumDelays', 3, 'vinit', -1, 'DelayOrder', 'Newest', 'includeCurrent', true), 4);
[v, r] = nflow_blocks_run_diagram(dNewest, names(4));
assert_isequal(r.status, 'done');
assert_isapprox([v{:}], [u, past(1, -1), past(2, -1), past(3, -1)], 1e-12);
%=============================================================================
% Oldest first, with the current sample last.
dCurrent = tdl_diagram(struct('NumDelays', 2, 'includeCurrent', 'on'), 3);
[v, r] = nflow_blocks_run_diagram(dCurrent, names(3));
assert_isequal(r.status, 'done');
assert_isapprox([v{:}], [past(2, 0), past(1, 0), u], 1e-12);
%=============================================================================
% Own sample time 0.2 s on a 0.1 s base step: hits at k = 0, 2, 4, ...; the
% output is held between hits.
dSlow = tdl_diagram(struct('NumDelays', 2, 'vinit', 5, 'samptime', 0.2), 2);
[v, r] = nflow_blocks_run_diagram(dSlow, names(2));
assert_isequal(r.status, 'done');
% At the hit k = 2m: [u(2m - 4), u(2m - 2)], held until the next hit.
y1 = zeros(11, 1);
y2 = zeros(11, 1);
for k = 0:10
  m = floor(k / 2);
  if m >= 2
    y1(k + 1) = u(2 * (m - 2) + 1);
  else
    y1(k + 1) = 5;
  end
  if m >= 1
    y2(k + 1) = u(2 * (m - 1) + 1);
  else
    y2(k + 1) = 5;
  end
end
assert_isapprox([v{:}], [y1, y2], 1e-12);
%=============================================================================
% The output is a vector of width N (N + 1 with the current sample).
d = tdl_diagram(struct('NumDelays', 3), 3);
d.blocks{end + 1} = blk('wv', 'ToWorkspace', 1, 0, struct('VariableName', 'nb_tdl_vec', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'));
d.connections{end + 1} = cn('b', 'wv', 0, 0);
[v, r] = nflow_blocks_run_diagram(d, 'nb_tdl_vec');
assert_isequal(r.status, 'done');
assert_isequal(size(v{1}), [11, 3]);
%=============================================================================
% Unsupported values are errors: NumDelays -1 (inferred), not an integer, an
% unknown order, a zero period, and a vector input.
bad = {struct('NumDelays', -1), struct('NumDelays', 1.5), struct('DelayOrder', 'Middle'), ...
       struct('samptime', 0), struct('includeCurrent', 'maybe')};
for k = 1:numel(bad)
  d = tdl_diagram(bad{k}, 1);
  [~, r] = nflow_blocks_run_diagram(d, names(1));
  assert_isequal(r.status, 'error');
end
d = tdl_diagram(struct('NumDelays', 1), 1);
d.blocks{1} = blk('r', 'Constant', 0, 1, struct('Value', [1 2]));
[~, r] = nflow_blocks_run_diagram(d, names(1));
assert_isequal(r.status, 'error');
%=============================================================================
% Generated code: one block with one output port per element.
f = nflow_blocks_write_json(dDefault);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'tdl_h4_b')));
assert_istrue(~isempty(strfind(src, 'out_b_p3')));
nflow_codegenerate(f, tempdir(), false, 'rust');
src = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(isempty(strfind(src, 'compile_error!')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
% A value the simulation refuses is never generated.
f = nflow_blocks_write_json(tdl_diagram(struct('NumDelays', 1.5), 1));
[~, fstem] = fileparts(f);
msg = '';
try
  nflow_codegenerate(f, tempdir(), false, 'C');
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'NumDelays')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dDefault, 'nb_tdl_num1', lang{1}, {'y1', 'y2', 'y3', 'y4'}, names(4), 1e-9, 1e-9);
    nflow_codegen_check_numeric(dNewest, 'nb_tdl_num2', lang{1}, {'y1', 'y2', 'y3', 'y4'}, names(4), 1e-9, 1e-9);
    nflow_codegen_check_numeric(dCurrent, 'nb_tdl_num3', lang{1}, {'y1', 'y2', 'y3'}, names(3), 1e-9, 1e-9);
    nflow_codegen_check_numeric(dSlow, 'nb_tdl_num4', lang{1}, {'y1', 'y2'}, names(2), 1e-9, 1e-9);
  end
end
%=============================================================================
% The ramp u(k) = 1 + k into the block, its output split by a Demux.
function d = tdl_diagram(params, width)
  blk = @(id, type, nin, nout, p) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', p);
  cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
  blocks = {blk('r', 'Ramp', 0, 1, struct('slope', 10, 'start', 0)), blk('one', 'Bias', 1, 1, struct('Bias', 1)), ...
      blk('b', 'TappedDelayLine', 1, 1, params), blk('dm', 'Demux', 1, width, struct('Outputs', width))};
  wires = {cn('r', 'one', 0, 0), cn('one', 'b', 0, 0), cn('b', 'dm', 0, 0)};
  d = nflow_blocks_block_diagram(blocks, wires, 'dm', width, 'nb_tdl_y');
end
%=============================================================================
