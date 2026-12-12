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
% Regression: Commented was applied before the variants and the model
% references were resolved, so a commented block inside a variant choice or
% inside a referenced model still ran. It is now applied to the resolved
% structure too, and a commented model reference is never loaded.
%=============================================================================
function writeModel(file, d)
  fid = fopen(file, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
end
%=============================================================================
function inner = gainChoice(k, commented)
  g = struct('Gain', k);
  if ~isempty(commented)
    g.Commented = commented;
  end
  inner = struct();
  inner.blocks = {...
    struct('id', 'in1', 'type', 'Inport', 'inputs', 0, 'outputs', 1, 'params', struct('Port', 1)), ...
    struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', g), ...
    struct('id', 'out1', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('Port', 1))};
  inner.connections = {...
    struct('from', 'in1', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'out1', 'fromIndex', 0, 'toIndex', 0)};
end
%=============================================================================
function d = hostModel(type, params)
  d = struct();
  d.blocks = {...
    struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 2)), ...
    struct('id', 'v', 'type', type, 'inputs', 1, 'outputs', 1, 'params', params), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', 'cs_y', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {...
    struct('from', 'c', 'to', 'v', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'v', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1; d.duration = 0.2; d.solver = 'discrete'; d.variables = struct('MODE', 1);
end
%=============================================================================
function [y, r] = runModel(d)
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  y = [];
  if strcmp(r.status, 'done')
    y = evalin('base', 'cs_y');
    y = y(:);
    evalin('base', 'clear(''cs_y'')');
  end
end
%=============================================================================
% A gain commented "through" inside the active variant choice is bypassed.
choices = {struct('name', 'a', 'condition', 'MODE == 1', 'subsystem', gainChoice(5, 'through'))};
[y, r] = runModel(hostModel('variantSubsystem', struct('Variants', {choices})));
assert_isequal(r.status, 'done');
assert_isequal(y, 2 * ones(numel(y), 1));
% Not commented: the gain runs.
choices = {struct('name', 'a', 'condition', 'MODE == 1', 'subsystem', gainChoice(5, ''))};
y = runModel(hostModel('variantSubsystem', struct('Variants', {choices})));
assert_isequal(y, 10 * ones(numel(y), 1));
%=============================================================================
% Inside a referenced model.
work = [tempname(), '_commented'];
mkdir(work);
child = struct();
child.blocks = {...
  struct('id', 'u', 'type', 'Inport', 'inputs', 0, 'outputs', 1, ...
    'params', struct('Port', 1)), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, ...
    'params', struct('Gain', 7, 'Commented', 'through')), ...
  struct('id', 'y', 'type', 'Outport', 'inputs', 1, 'outputs', 0, ...
    'params', struct('Port', 1))};
child.connections = {...
  struct('from', 'u', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'g', 'to', 'y', 'fromIndex', 0, 'toIndex', 0)};
child.sampleTime = 0.1; child.duration = 0.2; child.variables = struct();
writeModel([work, '/child.nflow'], child);
d = hostModel('ModelReference', struct('ModelName', 'child'));
d.baseDir = work;
[y, r] = runModel(d);
assert_isequal(r.status, 'done');
assert_isequal(y, 2 * ones(numel(y), 1));
%=============================================================================
% A commented model reference naming a missing model is not loaded.
d = hostModel('ModelReference', struct('ModelName', 'no_such_model', 'Commented', 'through'));
d.baseDir = work;
[y, r] = runModel(d);
assert_isequal(r.status, 'done');
assert_isequal(y, 2 * ones(numel(y), 1));
rmdir(work, 's');
%=============================================================================
