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
% Block parameters keep their shape: an expression text ("[1 2 3]",
% "[1 2; 3 4]", an array variable) is read as the array it denotes, at the top
% level as in a subsystem (where the mask parameters scope it), and the
% polynomials of TransferFcn and DiscreteTransferFcn read texts as lists.
%=============================================================================
function r = local_run(blocks, connections, variables)
  d = struct();
  d.blocks = blocks;
  d.connections = connections;
  d.sampleTime = 0.1;
  d.duration = 0.5;
  d.variables = variables;
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  assert_isequal(r.status, 'done');
end
%=============================================================================
function b = local_block(id, type, params)
  b = struct('id', id, 'type', type, 'inputs', 1, 'outputs', 1, 'params', params);
end
%=============================================================================
function c = local_wire(from, to)
  c = struct('from', from, 'to', to, 'fromIndex', 0, 'toIndex', 0);
end
%=============================================================================
% A Constant whose value is wrapped in a subsystem, the output displayed.
function v = local_constant_value(value, variables, inSubsystem, mask)
  k = local_block('k', 'Constant', struct('Value', value));
  if inSubsystem
    inner = struct();
    inner.blocks = {k, local_block('out1', 'Outport', struct('name', 'y', 'Port', 1))};
    inner.connections = {local_wire('k', 'out1')};
    params = struct('subsystem', inner);
    if nargin > 3
      names = fieldnames(mask);
      parameters = {};
      for i = 1:numel(names)
        parameters{end + 1} = struct('name', names{i}, 'type', 'edit', ...
          'evaluate', true, 'value', mask.(names{i}));
      end
      params.mask = struct('parameters', {parameters});
    end
    blocks = {local_block('k', 'SubSystem', params)};
  else
    blocks = {k};
  end
  blocks{end + 1} = local_block('d', 'Display', struct());
  r = local_run(blocks, {local_wire('k', 'd')}, variables);
  v = r.signals.k;
end
%=============================================================================
vars = struct('N', [1 2 3]);
%=============================================================================
% A vector text, an array variable, an expression over it.
assert_isequal(local_constant_value('[1 2 3]', vars, false), [1 2 3]);
assert_isequal(local_constant_value('[1 2 3]', vars, true), [1 2 3]);
assert_isequal(local_constant_value('N', vars, false), [1 2 3]);
assert_isequal(local_constant_value('N', vars, true), [1 2 3]);
assert_isequal(local_constant_value('2 * N', vars, true), [2 4 6]);
%=============================================================================
% A mask parameter scopes the expressions of the subsystem content.
assert_isequal(local_constant_value('a * [1 2]', vars, true, struct('a', 3)), [3 6]);
%=============================================================================
% TransferFcn: a text polynomial gives the same response as the numbers.
u = local_block('u', 'Constant', struct('Value', 1));
tfText = local_block('g', 'TransferFcn', struct('Numerator', '[1]', 'Denominator', '[1 1]'));
tfNum = local_block('g', 'TransferFcn', struct('Numerator', 1, 'Denominator', [1 1]));
wires = {local_wire('u', 'g'), local_wire('g', 'd')};
d = local_block('d', 'Display', struct());
a = local_run({u, tfText, d}, wires, struct());
b = local_run({u, tfNum, d}, wires, struct());
assert_isapprox(a.signals.g, b.signals.g, 1e-12);
assert_istrue(a.signals.g > 0.3);
%=============================================================================
% DiscreteTransferFcn: the same with texts (they read 0 before).
dtfText = local_block('g', 'DiscreteTransferFcn', ...
  struct('Numerator', '[1]', 'Denominator', '[1 -0.5]', 'SampleTime', 0.1));
dtfNum = local_block('g', 'DiscreteTransferFcn', ...
  struct('Numerator', 1, 'Denominator', [1 -0.5], 'SampleTime', 0.1));
a = local_run({u, dtfText, d}, wires, struct());
b = local_run({u, dtfNum, d}, wires, struct());
assert_isapprox(a.signals.g, b.signals.g, 1e-12);
assert_istrue(a.signals.g > 1);
%=============================================================================
% A text that names nothing is still reported before the run.
dj = struct('blocks', {{local_block('k', 'Constant', struct('Value', '[1 nope]')), ...
  local_block('d', 'Display', struct())}}, 'connections', {{local_wire('k', 'd')}}, ...
  'sampleTime', 0.1, 'duration', 0.5, 'variables', struct());
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(dj)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'nope') || contains(jsonencode(r), 'unresolved_parameter'));
%=============================================================================
% The empty matrix "[]" means "automatic", as a blank text does: an Outport
% InitialOutput set to '[]' (the editor's default) runs, at the top level as
% in a subsystem.
src = local_block('k', 'Constant', struct('Value', 2));
outTop = local_block('o', 'Outport', struct('name', 'y', 'Port', 1, 'InitialOutput', '[]'));
r = local_run({src, outTop, local_block('d', 'Display', struct())}, ...
  {local_wire('k', 'o'), local_wire('k', 'd')}, struct());
assert_isequal(r.signals.k, 2);
inner = struct();
inner.blocks = {local_block('k', 'Constant', struct('Value', 3)), ...
  local_block('out1', 'Outport', struct('name', 'y', 'Port', 1, 'InitialOutput', ' [ ] '))};
inner.connections = {local_wire('k', 'out1')};
sub = local_block('s', 'SubSystem', struct('subsystem', inner));
r = local_run({sub, local_block('d', 'Display', struct())}, {local_wire('s', 'd')}, struct());
assert_isequal(r.signals.s, 3);
%=============================================================================
