%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
% <--ENGLISH IMPOSED-->
%=============================================================================
% Coordinated FMU initialization: connected FMUs exchange their values while
% still in initialization mode, so a chain of direct-feedthrough FMUs starts
% consistent. constant(3) -> Feedthrough A -> Feedthrough B: B's output is
% already 3 at the start time (without coordination it would hold its start
% value 0 for the first sample).
%=============================================================================
skip_testsuite(~nelson.nflow.internal.fmiAvailable(), 'nflow_fmi runtime not available');
%=============================================================================
examplesDir = fullfile(modulepath('nflow_fmi'), 'examples');
fmus = {fullfile(examplesDir, 'Feedthrough.fmu')};
% The bundled FMI 2.0 Feedthrough has no Linux / macOS ARM64 binary.
if ~nflow_fmi_skip_bundled_fmi2_runtime()
  fmus{end + 1} = fullfile(examplesDir, 'Feedthrough_fmi2.fmu');
end
for f = 1:numel(fmus)
  fmuParams = struct('path', fmus{f}, ...
    'inputNames', {{'Float64_continuous_input'}}, ...
    'outputNames', {{'Float64_continuous_output'}});
  d = struct();
  d.blocks = {...
    struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 3)), ...
    struct('id', 'fa', 'type', 'fmu', 'inputs', 1, 'outputs', 1, 'params', fmuParams), ...
    struct('id', 'fb', 'type', 'fmu', 'inputs', 1, 'outputs', 1, 'params', fmuParams), ...
    struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
      'params', struct('VariableName', 'coord_y', 'SaveFormat', 'Array', ...
      'Decimation', 1, 'MaxDataPoints', 'inf'))};
  d.connections = {...
    struct('from', 'c', 'to', 'fa', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'fa', 'to', 'fb', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'fb', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  d.sampleTime = 0.1; d.duration = 0.5; d.solver = 'discrete'; d.variables = struct();
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  assert_isequal(r.status, 'done');
  y = evalin('base', 'coord_y'); y = y(:);
  evalin('base', 'clear(''coord_y'')');
  assert_istrue(numel(y) >= 6);
  % Consistent from the very first sample, and at every later one.
  assert_isapprox(y(1), 3, 1e-12);
  assert_isapprox(y, 3 * ones(size(y)), 1e-12);
end
%=============================================================================
