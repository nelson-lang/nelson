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
% The Port parameter of the Inport / Outport blocks sets the order of the
% ports: of a subsystem (over the document order of its blocks) and of a
% linearized model.
%=============================================================================
function b = local_block(id, type, params)
  b = struct('id', id, 'type', type, 'inputs', 1, 'outputs', 1, 'params', params);
end
%=============================================================================
function c = local_wire(from, to, fromIndex)
  c = struct('from', from, 'to', to, 'fromIndex', fromIndex, 'toIndex', 0);
end
%=============================================================================
% A subsystem with two outputs: the constant 1 on the Outport 'one', the
% constant 2 on the Outport 'two'. The document order says 'one' first; the
% Port numbers say 'two' first: the outer wire from port 0 reads 2.
inner = struct();
inner.blocks = {local_block('k1', 'Constant', struct('Value', 1)), ...
  local_block('k2', 'Constant', struct('Value', 2)), ...
  local_block('one', 'Outport', struct('Port', 2)), ...
  local_block('two', 'Outport', struct('Port', 1))};
inner.blocks{3}.outputs = 0;
inner.blocks{4}.outputs = 0;
inner.connections = {local_wire('k1', 'one', 0), local_wire('k2', 'two', 0)};
d = struct();
d.format = 'nflow-3';
d.blocks = {local_block('sub', 'SubSystem', struct('subsystem', inner)), ...
  local_block('first', 'Display', struct()), local_block('second', 'Display', struct())};
d.blocks{1}.outputs = 2;
d.connections = {local_wire('sub', 'first', 0), local_wire('sub', 'second', 1)};
d.sampleTime = 0.1;
d.duration = 0.3;
d.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
function v = local_display(r, id)
  v = [];
  for k = 1:numel(r.scopes)
    s = r.scopes(k);
    if iscell(r.scopes), s = r.scopes{k}; end
    if strcmp(s.id, id), v = s.value; end
  end
end
assert_isequal(local_display(r, 'first'), 2);
assert_isequal(local_display(r, 'second'), 1);
%=============================================================================
% Without Port numbers, the document order sets the order.
inner.blocks{3}.params = struct();
inner.blocks{4}.params = struct();
d.blocks{1}.params.subsystem = inner;
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(local_display(r, 'first'), 1);
assert_isequal(local_display(r, 'second'), 2);
%=============================================================================
% Two port blocks of one side cannot share a Port number.
inner.blocks{3}.params = struct('Port', 1);
inner.blocks{4}.params = struct('Port', 1);
d.blocks{1}.params.subsystem = inner;
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'error');
assert_istrue(startsWith(r.reason, 'duplicatePortNumber'));
assert_istrue(contains(r.reason, 'subsystem ''sub'''));
assert_istrue(contains(r.reason, '''one''') && contains(r.reason, '''two'''));
inner.blocks{4}.params = struct('Port', 0);
d.blocks{1}.params.subsystem = inner;
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_istrue(startsWith(r.reason, 'invalidPortNumber'));
%=============================================================================
% linmod: two inputs u1 (gain 1) and u2 (gain 10) summed into one output. The
% input order is the Port order: Port 1 is u2, so B = [10 1].
blocks = {local_block('u1', 'Inport', struct('Port', 2)), ...
  local_block('u2', 'Inport', struct('Port', 1)), ...
  local_block('g1', 'Gain', struct('Gain', 1)), ...
  local_block('g2', 'Gain', struct('Gain', 10)), ...
  local_block('s', 'Sum', struct('Inputs', '++')), ...
  local_block('y', 'Outport', struct('Port', 1))};
blocks{1}.inputs = 0;
blocks{2}.inputs = 0;
blocks{5}.inputs = 2;
blocks{6}.outputs = 0;
conns = {local_wire('u1', 'g1', 0), local_wire('u2', 'g2', 0), local_wire('g1', 's', 0), ...
  struct('from', 'g2', 'to', 's', 'fromIndex', 0, 'toIndex', 1), local_wire('s', 'y', 0)};
m = struct('format', 'nflow-3', 'blocks', {blocks}, 'connections', {conns}, 'sampleTime', 0.01, 'runtime', 1, ...
  'variables', struct());
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(m));
fclose(fid);
[A, B, C, D] = linmod(f);
rmfile(f);
assert_istrue(isempty(A));
assert_istrue(max(abs(D - [10 1])) < 1e-6);
%=============================================================================
