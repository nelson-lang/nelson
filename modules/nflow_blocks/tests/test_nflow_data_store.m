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
% Data Store Memory / Write / Read: a named memory shared without a wire,
% visible in its level and in the levels below it, scalar or vector.
%=============================================================================
% Memory 'M' starts at 0. A ramp (u = t) is written to 'M' every step; a Read of
% 'M' feeds ToWorkspace. Read(0) = initial 0; Read(k) = ramp(k-1) for k >= 1, so
% the recorded output is the ramp delayed by one step (0, 0, 0.1, 0.2, ..., 0.9).
%=============================================================================
evalin('base', 'clear(''ds_out'')');
d = struct();
d.blocks = {...
  struct('id', 'mem', 'type', 'DataStoreMemory', 'inputs', 0, 'outputs', 0, ...
    'params', struct('DataStoreName', 'M', 'InitialValue', 0)), ...
  struct('id', 'r', 'type', 'Ramp', 'inputs', 0, 'outputs', 1, ...
    'params', struct('slope', 1)), ...
  struct('id', 'wr', 'type', 'DataStoreWrite', 'inputs', 1, 'outputs', 0, ...
    'params', struct('DataStoreName', 'M')), ...
  struct('id', 'rd', 'type', 'DataStoreRead', 'inputs', 0, 'outputs', 1, ...
    'params', struct('DataStoreName', 'M')), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ds_out', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {...
  struct('from', 'r', 'to', 'wr', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'rd', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.1; d.duration = 1.0; d.solver = 'discrete'; d.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
y = evalin('base', 'ds_out'); y = y(:)';
% Every write of a store runs before every read of it, so a read answers with
% the value written this step - the ramp itself, not the ramp of the step
% before.
yexp = [0 0.1 0.2 0.3 0.4 0.5 0.6 0.7 0.8 0.9 1.0];
assert_isequal(numel(y), numel(yexp));
assert_istrue(max(abs(y - yexp)) < 1e-9);
evalin('base', 'clear(''ds_out'')');

%=============================================================================
% A Read or a Write needs a DataStoreMemory of its name in its level or in a
% level above it: a lone Read is an error that names the block and the store.
%=============================================================================
d2 = struct();
d2.blocks = {...
  struct('id', 'rd', 'type', 'DataStoreRead', 'inputs', 0, 'outputs', 1, ...
    'params', struct('DataStoreName', 'Unused')), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ds_out', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
d2.connections = {struct('from', 'rd', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
d2.sampleTime = 0.1; d2.duration = 0.3; d2.solver = 'discrete'; d2.variables = struct();
r2 = jsondecode(nelson.nflow.internal.simulate(jsonencode(d2)));
assert_isequal(r2.status, 'error');
assert_istrue(~isempty(strfind(r2.reason, 'dataStoreNotFound')));
assert_istrue(~isempty(strfind(r2.reason, '''rd''')));
assert_istrue(~isempty(strfind(r2.reason, '''Unused''')));
%=============================================================================
% Scope per level. The model level declares 'M' (InitialValue 1); the
% subsystem 'sub' declares its own 'M' (InitialValue 100) and holds a child
% subsystem 'leaf'. Inside 'sub' and 'leaf', 'M' is the memory of 'sub'; at
% the model level it is the model one. 'sub' writes 100 + ramp into its 'M'
% and 'leaf' reads it back; the model level writes 2 * ramp and reads it.
%=============================================================================
blk = @(id, type, nin, nout, params) struct('id', id, 'type', type, 'inputs', nin, 'outputs', nout, 'params', params);
cn = @(a, b, fi, ti) struct('from', a, 'to', b, 'fromIndex', fi, 'toIndex', ti);
leaf = struct();
leaf.blocks = {blk('rd', 'DataStoreRead', 0, 1, struct('DataStoreName', 'M')), ...
    blk('out1', 'Outport', 1, 0, struct('Port', 1))};
leaf.connections = {cn('rd', 'out1', 0, 0)};
sub = struct();
sub.blocks = {blk('mem', 'DataStoreMemory', 0, 0, struct('DataStoreName', 'M', 'InitialValue', 100)), ...
    blk('in1', 'Inport', 0, 1, struct('Port', 1)), ...
    blk('b', 'Bias', 1, 1, struct('Bias', 100)), ...
    blk('wr', 'DataStoreWrite', 1, 0, struct('DataStoreName', 'M')), ...
    blk('leaf', 'SubSystem', 0, 1, struct('subsystem', leaf)), ...
    blk('out1', 'Outport', 1, 0, struct('Port', 1))};
sub.connections = {cn('in1', 'b', 0, 0), cn('b', 'wr', 0, 0), cn('leaf', 'out1', 0, 0)};
blocks = {blk('mem', 'DataStoreMemory', 0, 0, struct('DataStoreName', 'M', 'InitialValue', 1)), ...
    blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), ...
    blk('g', 'Gain', 1, 1, struct('Gain', 2)), ...
    blk('wr', 'DataStoreWrite', 1, 0, struct('DataStoreName', 'M')), ...
    blk('rd', 'DataStoreRead', 0, 1, struct('DataStoreName', 'M')), ...
    blk('sub', 'SubSystem', 1, 1, struct('subsystem', sub)), ...
    blk('mx', 'Mux', 2, 1, struct('Inputs', 2)), ...
    blk('dm', 'Demux', 1, 2, struct('Outputs', 2))};
wires = {cn('r', 'g', 0, 0), cn('g', 'wr', 0, 0), cn('r', 'sub', 0, 0), cn('rd', 'mx', 0, 0), ...
    cn('sub', 'mx', 0, 1), cn('mx', 'dm', 0, 0)};
dScope = nflow_blocks_block_diagram(blocks, wires, 'dm', 2, 'ds_scope');
[v, r] = nflow_blocks_run_diagram(dScope, {'ds_scope1', 'ds_scope2'});
assert_isequal(r.status, 'done');
t = (0:10)' * 0.1;
assert_isapprox(v{1}(:), 2 * t, 1e-12);
assert_isapprox(v{2}(:), 100 + t, 1e-12);
% Without the memory (and the write) of 'sub', the Read of 'leaf' uses the
% nearest memory up its hierarchy: the model-level 'M'.
dUp = dScope;
dUp.blocks{6}.params.subsystem.blocks([1, 4]) = [];
dUp.blocks{6}.params.subsystem.connections(2) = [];
[v, r] = nflow_blocks_run_diagram(dUp, {'ds_scope1', 'ds_scope2'});
assert_isequal(r.status, 'done');
assert_isapprox(v{1}(:), 2 * t, 1e-12);
assert_isapprox(v{2}(:), 2 * t, 1e-12);
%=============================================================================
% Two memories of one name at one level are an error.
dDup = dScope;
dDup.blocks{end + 1} = blk('mem2', 'DataStoreMemory', 0, 0, struct('DataStoreName', 'M'));
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dDup)));
assert_isequal(r.status, 'error');
assert_istrue(~isempty(strfind(r.reason, 'dataStoreDuplicate')));
assert_istrue(~isempty(strfind(r.reason, 'mem2')));
% A memory below a level is not visible from it: without the model-level
% memory, the model-level Write and Read find none.
dBelow = dScope;
dBelow.blocks(1) = [];
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dBelow)));
assert_isequal(r.status, 'error');
assert_istrue(~isempty(strfind(r.reason, 'dataStoreNotFound')));
%=============================================================================
% A vector store: InitialValue [1 2 3] sets its width. Read alone, it gives
% the initial value; written with [10 20 30] * t, it gives the written value.
%=============================================================================
blocks = {blk('mem', 'DataStoreMemory', 0, 0, struct('DataStoreName', 'V', 'InitialValue', [1 2 3])), ...
    blk('rd', 'DataStoreRead', 0, 1, struct('DataStoreName', 'V')), ...
    blk('dm', 'Demux', 1, 3, struct('Outputs', 3))};
dInit = nflow_blocks_block_diagram(blocks, {cn('rd', 'dm', 0, 0)}, 'dm', 3, 'ds_vec');
[v, r] = nflow_blocks_run_diagram(dInit, {'ds_vec1', 'ds_vec2', 'ds_vec3'});
assert_isequal(r.status, 'done');
assert_isapprox([v{:}], repmat([1 2 3], 11, 1), 1e-12);
blocks = [blocks, {blk('c', 'Constant', 0, 1, struct('Value', [10 20 30])), ...
    blk('r', 'Ramp', 0, 1, struct('slope', 1, 'start', 0)), ...
    blk('p', 'Product', 2, 1, struct('Inputs', '**')), ...
    blk('wr', 'DataStoreWrite', 1, 0, struct('DataStoreName', 'V'))}];
wires = {cn('c', 'p', 0, 0), cn('r', 'p', 0, 1), cn('p', 'wr', 0, 0), cn('rd', 'dm', 0, 0)};
dVec = nflow_blocks_block_diagram(blocks, wires, 'dm', 3, 'ds_vec');
[v, r] = nflow_blocks_run_diagram(dVec, {'ds_vec1', 'ds_vec2', 'ds_vec3'});
assert_isequal(r.status, 'done');
assert_isapprox([v{:}], t * [10 20 30], 1e-12);
% A write of another width is an error.
dBad = dVec;
dBad.blocks{4}.params.Value = [10 20];
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dBad)));
assert_isequal(r.status, 'error');
%=============================================================================
% Generated code: the scoped stores get their own fields; the vector store
% one field per element.
f = nflow_blocks_write_json(dScope);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'double ds_M;')));
assert_istrue(~isempty(strfind(src, 'double ds_M_sub;')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
f = nflow_blocks_write_json(dInit);
[~, fstem] = fileparts(f);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'double ds_V__e2;')));
assert_istrue(~isempty(strfind(src, 's->ds_V__e2 = 3;')));
rmfile(f);
if isdir([tempdir(), fstem])
  rmdir([tempdir(), fstem], 's');
end
addpath(modulepath('nflow_engine', 'tests'));
for lang = {'C', 'rust'}
  if nelson.nflow.internal.codegenToolchain(lang{1})
    nflow_codegen_check_numeric(dScope, 'ds_scope_num', lang{1}, {'y1', 'y2'}, {'ds_scope1', 'ds_scope2'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dInit, 'ds_vec_num1', lang{1}, {'y1', 'y2', 'y3'}, {'ds_vec1', 'ds_vec2', 'ds_vec3'}, 1e-9, 1e-9);
    nflow_codegen_check_numeric(dVec, 'ds_vec_num2', lang{1}, {'y1', 'y2', 'y3'}, {'ds_vec1', 'ds_vec2', 'ds_vec3'}, 1e-9, 1e-9);
  end
end
%=============================================================================
% A write placed after every block with an output, with an Outport (the
% label path): the write has no output to measure and must not read past the
% signal table (an access violation before).
dReg = struct();
dReg.blocks = {...
  struct('id', 'mem', 'type', 'DataStoreMemory', 'inputs', 0, 'outputs', 0, ...
    'params', struct('DataStoreName', 'V', 'InitialValue', 5)), ...
  struct('id', 'c2', 'type', 'Constant', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Value', 7)), ...
  struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Value', 7)), ...
  struct('id', 'wr', 'type', 'DataStoreWrite', 'inputs', 1, 'outputs', 0, ...
    'params', struct('DataStoreName', 'V')), ...
  struct('id', 'y', 'type', 'Outport', 'inputs', 1, 'outputs', 0, ...
    'params', struct('Port', 1)), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'ds_reg', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
dReg.connections = {...
  struct('from', 'c', 'to', 'wr', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'c2', 'to', 'y', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'c2', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
dReg.sampleTime = 0.1; dReg.duration = 1.0; dReg.solver = 'discrete'; dReg.variables = struct();
for k = 1:20
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dReg)));
  assert_isequal(r.status, 'done');
end
evalin('base', 'clear(''ds_reg'')');
%=============================================================================
