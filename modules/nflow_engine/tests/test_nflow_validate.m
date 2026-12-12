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
% NFlow.validate: every example model of the repository is a valid nflow-3
% document, and an invalid one gets precise diagnostics (a JSON pointer and a
% message). The frozen nflow-3 goldens of tests/golden_format are valid too.
%=============================================================================
function has = local_has(diagnostics, path, text)
  has = false;
  for k = 1:numel(diagnostics)
    if strcmp(diagnostics(k).path, path) && ~isempty(strfind(diagnostics(k).message, text))
      has = true;
      return
    end
  end
end
%=============================================================================
addpath(modulepath('nflow_engine', 'tests'));
%=============================================================================
% Every repository model is valid.
models = nflow_snapshot_models();
problems = {};
checked = 0;
for k = 1:numel(models)
  [tf, d] = NFlow.validate(models(k).file);
  checked = checked + 1;
  if ~tf
    for j = 1:numel(d)
      problems{end + 1} = sprintf('%s %s: %s', models(k).key, d(j).path, d(j).message); %#ok<AGROW>
    end
  end
end
if ~isempty(problems)
  error('%d problem(s):\n%s', numel(problems), strjoin(problems, newline));
end
assert_istrue(checked > 100);
%=============================================================================
% A deliberately invalid model.
d = struct();
d.version = '1.0.0';
d.format = 'nflow-3';
d.name = 'invalid';
d.runtime = '10';
d.sampleTime = 0.1;
d.solver = 'rk99';
d.unknownKey = true;
d.blocks = {struct('id', 'k', 'type', 'Constant', 'x', 0, 'y', 0, 'params', struct('Value', 1)), ...
  struct('id', 'g', 'x', 0, 'y', 0, 'params', struct()), ...
  struct('id', 'k', 'type', 'Gain', 'params', struct(), 'color', 'red')};
d.connections = {struct('from', 'k', 'to', 'g', 'fromIndex', -1, 'toIndex', 0), ...
  struct('from', 'k', 'to', 'g', 'fromIndex', 0, 'toIndex', 0, 'waypoints', {{}})};
[tf, diagnostics] = NFlow.validate(d);
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '/runtime', 'expected a number, got a string'));
assert_istrue(local_has(diagnostics, '/solver', 'is not one of'));
assert_istrue(local_has(diagnostics, '', 'unknown key ''unknownKey'''));
assert_istrue(local_has(diagnostics, '/blocks/1', 'missing required key ''type'''));
assert_istrue(local_has(diagnostics, '/blocks/2', 'unknown key ''color'''));
assert_istrue(local_has(diagnostics, '/connections/0/fromIndex', 'at least 0'));
assert_istrue(local_has(diagnostics, '/connections/1', 'unknown key ''waypoints'''));
assert_istrue(local_has(diagnostics, '', 'two blocks share the id ''k'''));
%=============================================================================
% Block parameters checked against the kinds of the library manifests
% (paramSpecs): a choice, a text, an expression, a checkbox; also inside a
% subsystem.
inner = struct('blocks', {{struct('id', 'n', 'type', 'Logic', 'params', struct('Operator', 'nand'))}}, ...
  'connections', {{}});
d = struct('format', 'nflow-3', 'runtime', 10, 'connections', {{}});
d.blocks = {struct('id', 'l', 'type', 'Logic', 'params', struct('Operator', 'FOO')), ...
  struct('id', 'w', 'type', 'ToWorkspace', 'params', struct('VariableName', 3)), ...
  struct('id', 'g', 'type', 'Gain', 'params', struct('Gain', struct('a', 1))), ...
  struct('id', 'p', 'type', 'Product', 'params', struct('Inputs', 2)), ...
  struct('id', 'c', 'type', 'Constant', 'params', struct('Value', 'K * [1 2]')), ...
  struct('id', 's', 'type', 'SubSystem', 'params', struct('subsystem', inner)), ...
  struct('id', 'o', 'type', 'Scope', 'params', struct('ShowTickLabels', 'maybe')), ...
  struct('id', 'q', 'type', 'stringCompare', 'params', struct('CaseSensitive', 'off'))};
[tf, diagnostics] = NFlow.validate(d);
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '/blocks/0/params/Operator', 'expected one of ''AND'''));
assert_istrue(local_has(diagnostics, '/blocks/1/params/VariableName', 'must be text.'));
assert_istrue(local_has(diagnostics, '/blocks/2/params/Gain', 'must be a number, an array or an expression text'));
assert_istrue(local_has(diagnostics, '/blocks/5/params/subsystem/blocks/0/params/Operator', 'is "nand"'));
assert_istrue(local_has(diagnostics, '/blocks/6/params/ShowTickLabels', 'expected true or false'));
% A number of inputs, an expression text, a checkbox 'off': no finding.
assert_isequal(numel(diagnostics), 5);
%=============================================================================
% One spelling only: a historic value or name of the de facto standard's blocks
% is a finding that names the value or the name to use.
d = struct('format', 'nflow-3', 'runtime', 10, 'connections', {{}});
d.blocks = {struct('id', 'sw', 'type', 'Switch', 'params', struct('Criteria', 'ge')), ...
  struct('id', 'ro', 'type', 'RelationalOperator', 'params', struct('Operator', 'ne')), ...
  struct('id', 'cc', 'type', 'CompareToConstant', 'params', struct('relop', '!=')), ...
  struct('id', 'lg', 'type', 'Logic', 'params', struct('Operator', 'XNOR')), ...
  struct('id', 'mf', 'type', 'Math', 'params', struct('Function', 'sin')), ...
  struct('id', 'rl', 'type', 'Relay', 'params', struct('uHigh', 1)), ...
  struct('id', 'ok', 'type', 'Switch', 'params', struct('Criteria', 'u2 ~= 0'))};
[tf, diagnostics] = NFlow.validate(d);
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '/blocks/0/params/Criteria', 'use ''u2 >= Threshold'''));
assert_istrue(local_has(diagnostics, '/blocks/1/params/Operator', 'use ''~='''));
assert_istrue(local_has(diagnostics, '/blocks/2/params/relop', 'use ''~='''));
assert_istrue(local_has(diagnostics, '/blocks/3/params/Operator', 'use ''NXOR'''));
assert_istrue(local_has(diagnostics, '/blocks/4/params/Function', 'use a Trigonometry block'));
assert_istrue(local_has(diagnostics, '/blocks/5/params/uHigh', 'use ''OnSwitchValue'''));
assert_isequal(numel(diagnostics), 6);
%=============================================================================
% Only nflow-3 is valid: an nflow-2 document is a finding on its format.
d = struct('format', 'nflow-2', 'runtime', 10, 'blocks', {{}}, 'connections', {{}});
[tf, diagnostics] = NFlow.validate(d);
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '/format', 'expected "nflow-3", got "nflow-2"'));
%=============================================================================
% A file that is not JSON.
f = [tempname(), '.nflow'];
fid = fopen(f, 'wt');
fwrite(fid, '{"format": "nflow-3",');
fclose(fid);
[tf, diagnostics] = NFlow.validate(f);
rmfile(f);
assert_isfalse(tf);
assert_istrue(local_has(diagnostics, '', 'invalid JSON'));
%=============================================================================
% A schema keyword the validator does not implement is refused, never ignored.
assert_checkerror('nelson.nflow.internal.validate(''{}'', ''{"anyOf": []}'')', ...
  'invalid schema: unsupported schema keyword ''anyOf''');
assert_checkerror('nelson.nflow.internal.validate(''{}'', ''{"oneOf": []}'')', ...
  'invalid schema: ''oneOf'' must be a non-empty array');
%=============================================================================
