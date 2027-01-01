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
% <--C/C++ COMPILER REQUIRED-->
%=============================================================================
% The exported FMUs are validated and simulated by FMPy.
% Runs when NFLOW_XVAL_PYTHON names a Python with fmpy.
%=============================================================================
py = getenv('NFLOW_XVAL_PYTHON');
skip_testsuite(~__nflow_fmi_available__() || isempty(py), 'NFLOW_XVAL_PYTHON not set');
wd = tempname();
mkdir(wd);

gain = struct();
gain.blocks = {...
  struct('id', 'in', 'type', 'Inport', 'inputs', 0, 'outputs', 1, 'params', struct('name', 'u')), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', 2)), ...
  struct('id', 'out', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'y'))};
gain.connections = {...
  struct('from', 'in', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'g', 'to', 'out', 'fromIndex', 0, 'toIndex', 0)};
gain.sampleTime = 0.01; gain.runtime = 1; gain.variables = struct();

osc = struct();
osc.solver = 'ode45';
osc.blocks = {...
  struct('id', 'iv', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, 'params', struct('InitialCondition', 0)), ...
  struct('id', 'ix', 'type', 'Integrator', 'inputs', 1, 'outputs', 1, 'params', struct('InitialCondition', 1)), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', -1)), ...
  struct('id', 'out', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'x'))};
osc.connections = {...
  struct('from', 'g', 'to', 'iv', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'iv', 'to', 'ix', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'ix', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'ix', 'to', 'out', 'fromIndex', 0, 'toIndex', 0)};
osc.sampleTime = 0.01; osc.runtime = 3; osc.variables = struct();

filewrite([wd, '/Gain.nflow'], jsonencode(gain));
filewrite([wd, '/Oscillator.nflow'], jsonencode(osc));
gainFmu = NFlow.exportfmu([wd, '/Gain.nflow'], wd);
oscFmu = NFlow.exportfmu([wd, '/Oscillator.nflow'], wd);

script = [modulepath('nflow_fmi', 'tests'), '/fixtures/check_export.py'];
[st, msg] = system(['"', py, '" -I "', script, '" "', gainFmu, '" "', oscFmu, '"']);
assert_isequal(st, 0, msg);
rmdir(wd, 's');
%=============================================================================
