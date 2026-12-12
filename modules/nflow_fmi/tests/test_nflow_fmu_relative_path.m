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
% A relative FMU path is resolved against the folder of the model file, whatever
% the current folder, whether sim receives the file or a loaded model.
%=============================================================================
skip_testsuite(~nelson.nflow.internal.fmiAvailable(), 'nflow_fmi runtime not available');
work = [tempname(), '_fmu_relpath'];
mkdir([work, '/model']);
mkdir([work, '/elsewhere']);
copyfile([modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], [work, '/model/Dahlquist.fmu']);
fmu = struct('id', 'D', 'type', 'fmu', 'inputs', 0, 'outputs', 1, 'x', 80, 'y', 80, 'rotation', 0, ...
  'params', struct('path', 'Dahlquist.fmu', 'numInputs', 0, 'numOutputs', 1, ...
  'inputNames', {{}}, 'outputNames', {{'x'}}));
tw = struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, 'x', 300, 'y', 80, 'rotation', 0, ...
  'params', struct('VariableName', 'relx', 'SaveFormat', 'Array', 'Decimation', 1, 'MaxDataPoints', 'inf'));
d = struct('version', '1.0.0', 'format', 'nflow-3', 'name', 'fmu_relpath', 'blocks', {{fmu, tw}}, ...
  'connections', {{struct('from', 'D', 'fromIndex', 0, 'to', 'tw', 'toIndex', 0)}}, ...
  'variables', '', 'startTime', 0, 'runtime', 1, 'sampleTime', 0.1, 'solver', 'discrete');
modelFile = [work, '/model/fmu_relpath.nflow'];
fid = fopen(modelFile, 'wt');
fwrite(fid, jsonencode(d));
fclose(fid);
cur = pwd();
cd([work, '/elsewhere']);
try
  out = sim(modelFile);
  x = out.logsout(1).values;
  assert_istrue(x(1) == 1 && x(end) < 1);
  % Relative model path, from a sibling folder.
  out = sim('../model/fmu_relpath.nflow');
  assert_isequal(out.logsout(1).values, x);
  % A loaded model keeps the folder of its file.
  load_system(modelFile);
  out = sim('fmu_relpath');
  assert_isequal(out.logsout(1).values, x);
  close_system('fmu_relpath', 0);
catch e
  cd(cur);
  rethrow(e);
end
cd(cur);
rmdir(work, 's');
%=============================================================================
