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
% Typed model parameters ('parameters'): a name, a value and optional data
% type, unit, minimum, maximum and description. The value joins the model
% workspace like a variable, checked against its range and data type.
%=============================================================================
function p = mp_write(doc)
  p = [tempname(), '.nflow'];
  fid = fopen(p, 'w');
  fwrite(fid, jsonencode(doc));
  fclose(fid);
end
%=============================================================================
function doc = mp_doc(params, variables)
  c = struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 'k * 2'));
  tw = struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, 'params', struct('VariableName', 'y'));
  conns = {struct('from', 'c', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  doc = struct('format', 'nflow-3', 'name', 'mp', 'blocks', {{c, tw}}, 'connections', {conns}, ...
    'runtime', 0.1, 'sampleTime', 0.05, 'variables', variables, 'parameters', {params});
end
%=============================================================================
function y = mp_run(params, variables)
  out = sim(mp_write(mp_doc(params, variables)));
  y = out.logsout(1).values(end);
end
%=============================================================================
k = struct('name', 'k', 'value', 1.5, 'dataType', 'double', 'unit', 'm', 'min', 0, 'max', 10, ...
  'description', 'gain of the test');
assert_isequal(mp_run({k}, ''), 3);
% An assignment in the variables text overrides the parameter.
assert_isequal(mp_run({k}, sprintf('k = 4;\n')), 8);
% The value is stored with its data type.
k8 = struct('name', 'k', 'value', 3, 'dataType', 'int8');
assert_isequal(mp_run({k8}, ''), 6);
kb = struct('name', 'k', 'value', 5, 'dataType', 'boolean');
assert_isequal(mp_run({kb}, ''), 2);
%=============================================================================
% Range and type errors.
bad = k;
bad.value = 12;
id = '';
try
  mp_run({bad}, '');
catch e
  id = e.identifier;
end
assert_isequal(id, 'Nelson:nflow_engine:parameterOutOfRange:maximum');
bad = struct('name', 'k', 'value', 2.5, 'dataType', 'int32');
id = '';
try
  mp_run({bad}, '');
catch e
  id = e.identifier;
end
assert_isequal(id, 'Nelson:nflow_engine:parameterType');
%=============================================================================
% The parameters are kept when the model is loaded and saved.
file = mp_write(mp_doc({k}, ''));
load_system(file);
target = [tempname(), '.nflow'];
save_system('mp', target);
close_system('mp', 0);
m = jsondecode(fileread(target));
prm = m.parameters;
if iscell(prm)
  prm = prm{1};
end
assert_isequal(prm.name, 'k');
assert_isequal(prm.unit, 'm');
assert_isequal(prm.max, 10);
%=============================================================================
