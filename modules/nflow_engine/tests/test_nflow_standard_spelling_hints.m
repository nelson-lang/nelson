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
% One spelling only (I8.4), no conversion (I8.5): a document of the nflow-2
% development format is no longer read, and an nflow-3 document that still
% carries a historic block type name or parameter spelling is refused before
% it runs with an error that names the expected one.
%=============================================================================
function d = local_model(type, params, fmt)
  d = struct();
  if ~isempty(fmt)
    d.format = fmt;
  end
  d.blocks = { ...
    struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 0.5)), ...
    struct('id', 'b', 'type', type, 'inputs', 1, 'outputs', 1, 'params', params), ...
    struct('id', 'w', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', 'ss_hint', 'SaveFormat', 'Array'))};
  d.connections = { ...
    struct('from', 'c', 'to', 'b', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'b', 'to', 'w', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1;
  d.duration = 0.2;
  d.solver = 'discrete';
  d.variables = struct();
end
%=============================================================================
function msg = local_reason(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  msg = '';
  if isfield(r, 'reason')
    msg = r.reason;
  end
end
%=============================================================================
% An nflow-2 file is refused as a whole, before its spellings are looked at.
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, jsonencode(local_model('switch', struct('Criteria', 'ge'), 'nflow-2')));
fclose(fid);
id = '';
try
  load_system(f);
catch e
  id = e.identifier;
end
assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion');
rmfile(f);
msg = local_reason(local_model('Switch', struct('Criteria', 'ge'), 'nflow-2'));
assert_istrue(contains(msg, 'Format ''nflow-2'' is no longer read'));
%=============================================================================
% An nflow-3 document (with or without format) gives the expected spelling.
hints = { ...
  'Switch', struct('Criteria', 'ge'), 'use ''u2 >= Threshold'''; ...
  'Switch', struct('Criteria', 'gt'), 'use ''u2 > Threshold'''; ...
  'Switch', struct('Criteria', 'ne', 'Threshold', 5), 'not with Threshold'; ...
  'RelationalOperator', struct('Operator', 'ge'), 'use ''>='''; ...
  'RelationalOperator', struct('Criteria', '>'), 'give the comparison in ''Operator'''; ...
  'CompareToConstant', struct('relop', 'ne', 'const', 1), 'use ''~='''; ...
  'Logic', struct('Operator', 'XNOR'), 'use ''NXOR'''; ...
  'Math', struct('Function', 'sin'), 'use a Trigonometry block'; ...
  'Math', struct('Function', 'sign'), 'use a Signum block'; ...
  'Relay', struct('uHigh', 1), 'use ''OnSwitchValue'''};
for fmt = {'nflow-3', ''}
  for k = 1:size(hints, 1)
    msg = local_reason(local_model(hints{k, 1}, hints{k, 2}, fmt{1}));
    assert_istrue(contains(msg, ['(', hints{k, 1}, ')']));
    assert_istrue(contains(msg, hints{k, 3}));
  end
end
%=============================================================================
% A former block type name gives the current one, nothing is converted.
types = { ...
  'switch', 'Block type ''switch'' was renamed to ''Switch''.'; ...
  'hysteresis', 'Block type ''hysteresis'' was renamed to ''Relay''.'; ...
  'pid', 'was renamed to ''PID1dof'''; ...
  'and', 'Block type ''and'' was merged into ''Logic'' (Operator = ''AND'').'; ...
  'labelSource', 'Block type ''labelSource'' was replaced by ''From'', or by ''Inport'' for a port of its level.'};
for k = 1:size(types, 1)
  msg = local_reason(local_model(types{k, 1}, struct(), 'nflow-3'));
  assert_istrue(contains(msg, types{k, 2}));
end
%=============================================================================
% The spellings of the de facto standard run.
d = local_model('Switch', struct('Criteria', 'u2 >= Threshold', 'Threshold', 0), 'nflow-3');
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
evalin('base', 'clear(''ss_hint'')');
%=============================================================================
