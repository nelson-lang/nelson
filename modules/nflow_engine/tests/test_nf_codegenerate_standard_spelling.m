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
%=============================================================================
% One spelling only (I8.4, I6.9): the generated C and Rust code follows the
% parameters of the de facto standard (Relay OnSwitchValue / OffSwitchValue /
% OnOutputValue / OffOutputValue, Switch 'u2 ~= 0', comparison '~='), and a
% historic spelling is refused before any code is written, naming the value
% or the parameter to use.
%=============================================================================
d = struct();
d.format = 'nflow-3';
d.blocks = {...
  struct('id', 's', 'type', 'Sin', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Amplitude', 2, 'Frequency', 2 * pi)), ...
  struct('id', 'r', 'type', 'Relay', 'inputs', 1, 'outputs', 1, ...
    'params', struct('OnSwitchValue', 1, 'OffSwitchValue', -1, 'OnOutputValue', 3, ...
      'OffOutputValue', -2)), ...
  struct('id', 'z', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 0)), ...
  struct('id', 'sw', 'type', 'Switch', 'inputs', 3, 'outputs', 1, ...
    'params', struct('Criteria', 'u2 ~= 0', 'Threshold', 5)), ...
  struct('id', 'ne', 'type', 'CompareToZero', 'inputs', 1, 'outputs', 1, ...
    'params', struct('relop', '~=')), ...
  struct('id', 'y', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'y')), ...
  struct('id', 'q', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'q')), ...
  struct('id', 'n', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'n')), ...
  struct('id', 'ty', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nfstd_y', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf')), ...
  struct('id', 'tq', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nfstd_q', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf')), ...
  struct('id', 'tn', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nfstd_n', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {...
  struct('from', 's', 'to', 'r', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'r', 'to', 'sw', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 's', 'to', 'sw', 'fromIndex', 0, 'toIndex', 1), ...
  struct('from', 'z', 'to', 'sw', 'fromIndex', 0, 'toIndex', 2), ...
  struct('from', 's', 'to', 'ne', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'r', 'to', 'y', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'sw', 'to', 'q', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'ne', 'to', 'n', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'r', 'to', 'ty', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'sw', 'to', 'tq', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'ne', 'to', 'tn', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.02;
d.duration = 2.0;
d.solver = 'discrete';
d.variables = struct();
%=============================================================================
% Simulation: the relay latches between its on and off outputs.
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
ysim = evalin('base', 'nfstd_y');
assert_isequal(max(ysim), 3);
assert_isequal(min(ysim), -2);
evalin('base', 'clear(''nfstd_y'', ''nfstd_q'', ''nfstd_n'')');
%=============================================================================
% Generated sources: the relay compares with its switch points; 'u2 ~= 0' and
% '~=' are an inequality with 0.
f = [tempname(), '.nflow'];
[~, fstem] = fileparts(f);
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
nflow_codegenerate(f, tempdir(), false, 'C');
src = fileread([tempdir(), fstem, '/model.c']);
assert_istrue(~isempty(strfind(src, 'hyst_r')));
assert_istrue(~isempty(strfind(src, '!= 0')));
nflow_codegenerate(f, tempdir(), false, 'rust');
srcR = fileread([tempdir(), fstem, '/src/lib.rs']);
assert_istrue(~isempty(strfind(srcR, 'hyst_r')));
rmfile(f);
%=============================================================================
% Compiled numeric equivalence vs the simulator (both targets).
if nelson.nflow.internal.codegenToolchain('C')
  nflow_codegen_check_numeric(d, 'nfstd_num', 'C', {'y', 'q', 'n'}, {'nfstd_y', 'nfstd_q', 'nfstd_n'}, 0, 0);
  if nelson.nflow.internal.codegenToolchain('rust')
    nflow_codegen_check_numeric(d, 'nfstd_num', 'rust', {'y', 'q', 'n'}, {'nfstd_y', 'nfstd_q', 'nfstd_n'}, 0, 0);
  end
end
%=============================================================================
% A historic spelling is refused by the code generation, naming what to use.
bad = {2, struct('uHigh', 1), 'use ''OnSwitchValue'''; ...
  4, struct('Criteria', 'ne', 'Threshold', 0), 'use ''u2 ~= 0'''; ...
  5, struct('relop', 'ne'), 'use ''~='''};
for k = 1:size(bad, 1)
  db = d;
  db.blocks{bad{k, 1}}.params = bad{k, 2};
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(db));
  fclose(fid);
  msg = '';
  try
    nflow_codegenerate(f, tempdir(), false, 'C');
  catch e
    msg = e.message;
  end
  rmfile(f);
  assert_istrue(~isempty(strfind(msg, 'Code generation:')));
  assert_istrue(~isempty(strfind(msg, bad{k, 3})));
end
%=============================================================================
