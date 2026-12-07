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
% Model reference: a modelReference block runs another .nflow model as a
% subsystem. Its ports are the external ports of the referenced model, the
% referenced model's variables are its own scope (overridden per instance by
% ParameterArguments), references nest, and a cycle is an error.
%=============================================================================
function writeModel(file, d)
  fid = fopen(file, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
end
%=============================================================================
function d = gainModel(gainParam, vars)
  % u -> gain -> y, with external ports.
  d = struct();
  d.blocks = {...
    struct('id', 'u', 'type', 'labelSource', 'inputs', 0, 'outputs', 1, ...
      'params', struct('GotoTag', 'u', 'isExternalPort', true, 'Port', 1)), ...
    struct('id', 'g', 'type', 'gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', gainParam)), ...
    struct('id', 'y', 'type', 'labelSink', 'inputs', 1, 'outputs', 1, ...
      'params', struct('GotoTag', 'y', 'isExternalPort', true, 'Port', 1))};
  d.connections = {...
    struct('from', 'u', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'g', 'to', 'y', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1; d.duration = 0.2; d.variables = vars;
end
%=============================================================================
function d = parentModel(refParams, baseDir, vars)
  d = struct();
  d.blocks = {...
    struct('id', 'c', 'type', 'constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 2)), ...
    struct('id', 'm', 'type', 'modelReference', 'inputs', 1, 'outputs', 1, 'params', refParams), ...
    struct('id', 'tw', 'type', 'toWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', 'ref_y', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {...
    struct('from', 'c', 'to', 'm', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'm', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1; d.duration = 0.2; d.solver = 'discrete'; d.variables = vars;
  d.baseDir = baseDir;
end
%=============================================================================
function [y, r] = runModel(d)
  r = jsondecode(__nflow_simulate__(jsonencode(d)));
  y = [];
  if strcmp(r.status, 'done')
    y = evalin('base', 'ref_y');
    y = y(:);
    evalin('base', 'clear(''ref_y'')');
  end
end
%=============================================================================
work = [tempname(), '_modelref'];
mkdir(work);
writeModel([work, '/child.nflow'], gainModel('k', struct('k', 4)));
% The referenced model's own variable (the parent's k does not leak in).
[y, r] = runModel(parentModel(struct('ModelName', 'child'), work, struct('k', 100)));
assert_isequal(r.status, 'done');
assert_isequal(y, 8 * ones(numel(y), 1));
% Instance value of a model argument.
y = runModel(parentModel(struct('ModelName', 'child.nflow', 'ParameterArguments', struct('k', 5)), work, struct()));
assert_isequal(y, 10 * ones(numel(y), 1));
% Nested references resolve against the folder of the referencing model.
mkdir([work, '/sub']);
writeModel([work, '/sub/leaf.nflow'], gainModel(3, struct()));
mid = gainModel(1, struct());
mid.blocks{2} = struct('id', 'g', 'type', 'modelReference', 'inputs', 1, 'outputs', 1, ...
  'params', struct('ModelName', 'sub/leaf'));
writeModel([work, '/mid.nflow'], mid);
y = runModel(parentModel(struct('ModelName', 'mid'), work, struct()));
assert_isequal(y, 6 * ones(numel(y), 1));
% A missing model and a reference cycle are errors.
[~, r] = runModel(parentModel(struct('ModelName', 'nothing'), work, struct()));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'model not found'));
loop = gainModel(1, struct());
loop.blocks{2} = struct('id', 'g', 'type', 'modelReference', 'inputs', 1, 'outputs', 1, ...
  'params', struct('ModelName', 'loop'));
writeModel([work, '/loop.nflow'], loop);
[~, r] = runModel(parentModel(struct('ModelName', 'loop'), work, struct()));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'references itself'));
% The referenced model also runs through sim with a model file.
parent = parentModel(struct('ModelName', 'child'), '', struct());
parent = rmfield(parent, 'baseDir');
writeModel([work, '/parent.nflow'], parent);
out = sim([work, '/parent.nflow']);
y = evalin('base', 'ref_y');
evalin('base', 'clear(''ref_y'')');
assert_isequal(y(:), 8 * ones(numel(y), 1));
rmdir(work, 's');
%=============================================================================
