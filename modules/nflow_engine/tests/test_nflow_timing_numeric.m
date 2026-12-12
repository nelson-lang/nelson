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
% Regression: a text "runtime" ("runtime": "10") or "sampleTime" was ignored by
% the engine (silent fall back to 10 s and 0.01 s) while the code generator
% parsed it. The format stores timing fields as numbers: sim(), the engine and
% the code generator now refuse a text value and name the field.
%=============================================================================
function f = local_write(d)
  f = [tempname(), '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
end
function msg = local_sim(d)
  f = local_write(d);
  msg = '';
  try
    sim(f);
  catch e
    msg = e.message;
  end
  rmfile(f);
end
function d = local_doc()
  d = struct();
  d.version = '1.0.0';
  d.format = 'nflow-3';
  d.name = 'timing_numeric';
  d.runtime = 0.3;
  d.sampleTime = 0.1;
  d.blocks = {...
    struct('id', 'k', 'type', 'Constant', 'x', 40, 'y', 100, 'rotation', 0, ...
      'params', struct('Value', 1)), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'x', 240, 'y', 100, 'rotation', 0, ...
      'params', struct('VariableName', 'y_timing', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {struct('from', 'k', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
end
%=============================================================================
% sim() refuses a text timing field and names it.
for key = {'runtime', 'sampleTime', 'startTime'}
  d = local_doc();
  d.(key{1}) = '10';
  msg = local_sim(d);
  assert_istrue(~isempty(strfind(msg, key{1})));
  assert_istrue(~isempty(strfind(msg, 'must be a number')));
end
%=============================================================================
% The engine refuses it too when it is reached without sim().
d = local_doc();
d.runtime = '10';
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d), '{}'));
assert_isequal(r.status, 'error');
assert_istrue(~isempty(strfind(r.reason, '''runtime'' must be a number')));
%=============================================================================
% The code generator reports it instead of parsing the text.
d = local_doc();
d.runtime = '10';
f = local_write(d);
ok = false;
try
  nflow_codegenerate(f, tempdir(), false, 'C');
catch e
  ok = ~isempty(strfind(e.message, 'must be a number'));
end
rmfile(f);
assert_istrue(ok);
%=============================================================================
% The numeric form runs.
assert_isequal(local_sim(local_doc()), '');
evalin('base', 'clear(''y_timing'')');
%=============================================================================
