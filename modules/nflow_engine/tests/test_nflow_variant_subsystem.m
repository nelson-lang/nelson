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
% Variant Subsystem: the active choice is selected by its condition over the
% model variables (expression mode), by name (label mode), or falls back to
% the (default) choice.
%=============================================================================
function inner = gainChoice(k)
  inner = struct();
  inner.blocks = {...
    struct('id', 'in1', 'type', 'labelSource', 'inputs', 0, 'outputs', 1, 'params', struct('label', 'in1')), ...
    struct('id', 'g', 'type', 'gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', k)), ...
    struct('id', 'out1', 'type', 'labelSink', 'inputs', 1, 'outputs', 1, 'params', struct('label', 'out1'))};
  inner.connections = {...
    struct('from', 'in1', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'out1', 'fromIndex', 0, 'toIndex', 0)};
  inner.externalInputs = {struct('id', 'in1', 'name', 'in1')};
  inner.externalOutputs = {struct('id', 'out1', 'name', 'out1')};
end
%=============================================================================
function d = variantModel(variants, extra, vars)
  params = struct('Variants', {variants});
  f = fieldnames(extra);
  for k = 1:numel(f)
    params.(f{k}) = extra.(f{k});
  end
  d = struct();
  d.blocks = {...
    struct('id', 'c', 'type', 'constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 1)), ...
    struct('id', 'v', 'type', 'variantSubsystem', 'inputs', 1, 'outputs', 1, 'params', params), ...
    struct('id', 'tw', 'type', 'toWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', 'var_y', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {...
    struct('from', 'c', 'to', 'v', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'v', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1; d.duration = 0.2; d.solver = 'discrete'; d.variables = vars;
end
%=============================================================================
function [y, r] = runModel(d)
  r = jsondecode(__nflow_simulate__(jsonencode(d)));
  y = [];
  if strcmp(r.status, 'done')
    y = evalin('base', 'var_y');
    y = y(:);
    evalin('base', 'clear(''var_y'')');
  end
end
%=============================================================================
choices = {struct('name', 'double', 'condition', 'MODE == 1', 'subsystem', gainChoice(2)), ...
  struct('name', 'triple', 'condition', 'MODE == 2', 'subsystem', gainChoice(3))};
% Expression mode.
y = runModel(variantModel(choices, struct(), struct('MODE', 1)));
assert_isequal(y, 2 * ones(numel(y), 1));
y = runModel(variantModel(choices, struct(), struct('MODE', 2)));
assert_isequal(y, 3 * ones(numel(y), 1));
% No condition holds and no default choice: an error naming the block.
[~, r] = runModel(variantModel(choices, struct(), struct('MODE', 3)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'no variant condition holds'));
assert_istrue(contains(r.reason, '''v'''));
% The (default) choice.
withDefault = [choices, {struct('name', 'unit', 'condition', '(default)', 'subsystem', gainChoice(1))}];
y = runModel(variantModel(withDefault, struct(), struct('MODE', 3)));
assert_isequal(y, ones(numel(y), 1));
% Label mode overrides the conditions.
y = runModel(variantModel(choices, struct('LabelModeActiveChoice', 'triple'), struct('MODE', 1)));
assert_isequal(y, 3 * ones(numel(y), 1));
[~, r] = runModel(variantModel(choices, struct('LabelModeActiveChoice', 'none'), struct('MODE', 1)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'no variant choice named'));
% Logical and relational operators, parentheses and arithmetic operands.
logical = {struct('name', 'a', 'condition', '(MODE > 1 && K ~= 0) || false', 'subsystem', gainChoice(5)), ...
  struct('name', 'b', 'condition', '!(MODE >= 2*1)', 'subsystem', gainChoice(7))};
y = runModel(variantModel(logical, struct(), struct('MODE', 2, 'K', 1)));
assert_isequal(y, 5 * ones(numel(y), 1));
y = runModel(variantModel(logical, struct(), struct('MODE', 1, 'K', 1)));
assert_isequal(y, 7 * ones(numel(y), 1));
% An invalid condition is an error.
bad = {struct('name', 'x', 'condition', 'MODE ==', 'subsystem', gainChoice(1))};
[~, r] = runModel(variantModel(bad, struct(), struct('MODE', 1)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'invalid condition'));
% A variant subsystem inside a subsystem sees the model variables.
d = variantModel(choices, struct(), struct('MODE', 2));
outer = struct('blocks', {{d.blocks{2}, ...
  struct('id', 'in1', 'type', 'labelSource', 'inputs', 0, 'outputs', 1, 'params', struct('label', 'in1')), ...
  struct('id', 'out1', 'type', 'labelSink', 'inputs', 1, 'outputs', 1, 'params', struct('label', 'out1'))}}, ...
  'connections', {{struct('from', 'in1', 'to', 'v', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'v', 'to', 'out1', 'fromIndex', 0, 'toIndex', 0)}}, ...
  'externalInputs', {{struct('id', 'in1', 'name', 'in1')}}, ...
  'externalOutputs', {{struct('id', 'out1', 'name', 'out1')}});
d.blocks{2} = struct('id', 'v', 'type', 'subsystem', 'inputs', 1, 'outputs', 1, 'params', struct('subsystem', outer));
y = runModel(d);
assert_isequal(y, 3 * ones(numel(y), 1));
%=============================================================================
