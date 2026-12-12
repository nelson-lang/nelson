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
% <--SEQUENTIAL TEST REQUIRED-->
%=============================================================================
% A Co-Simulation FMU next to continuous states runs with a variable-step
% solver: the FMU is never stepped past the stop time it was initialized with
% (the Dahlquist FMU refuses such a step).
%=============================================================================
skip_testsuite(~nelson.nflow.internal.fmiAvailable(), 'nflow_fmi runtime not available');
work = [tempname(), '_fmu_cs_continuous'];
mkdir(work);
fmu = struct('id', 'D', 'type', 'fmu', 'inputs', 0, 'outputs', 1, 'x', 80, 'y', 80, 'rotation', 0, ...
  'params', struct('path', [modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], ...
  'numInputs', 0, 'numOutputs', 1, 'inputNames', {{}}, 'outputNames', {{'x'}}));
k = struct('id', 'k', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'x', 80, 'y', 200, 'rotation', 0, ...
  'params', struct('Value', 1));
int = struct('id', 'int', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, 'x', 200, 'y', 200, 'rotation', 0, ...
  'params', struct('InitialCondition', 0));
tw1 = struct('id', 'tw1', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, 'x', 300, 'y', 80, 'rotation', 0, ...
  'params', struct('VariableName', 'csx', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'));
tw2 = struct('id', 'tw2', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, 'x', 300, 'y', 200, 'rotation', 0, ...
  'params', struct('VariableName', 'csi', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'));
conns = {struct('from', 'D', 'fromIndex', 0, 'to', 'tw1', 'toIndex', 0), ...
  struct('from', 'k', 'fromIndex', 0, 'to', 'int', 'toIndex', 0), ...
  struct('from', 'int', 'fromIndex', 0, 'to', 'tw2', 'toIndex', 0)};
solvers = {'ode45', 'ode4'};
for s = 1:numel(solvers)
  d = struct('version', '1.0.0', 'format', 'nflow-3', 'name', 'fmu_cs_continuous', ...
    'blocks', {{fmu, k, int, tw1, tw2}}, 'connections', {conns}, ...
    'variables', '', 'startTime', 0, 'runtime', 1, 'sampleTime', 0.1, 'solver', solvers{s});
  f = [work, '/m_', solvers{s}, '.nflow'];
  fid = fopen(f, 'wt');
  fwrite(fid, jsonencode(d));
  fclose(fid);
  out = sim(f);
  names = {out.logsout.name};
  x = out.logsout(find(strcmp(names, 'csx'), 1)).values;
  i = out.logsout(find(strcmp(names, 'csi'), 1)).values;
  t = out.logsout(find(strcmp(names, 'csx'), 1)).time;
  assert_istrue(abs(t(end) - 1) < 1e-9);
  assert_isequal(x(1), 1);
  assert_istrue(all(diff(x(:)) < 0));
  assert_istrue(abs(i(end) - 1) < 1e-6);
end
rmdir(work, 's');
%=============================================================================
