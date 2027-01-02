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
% FMUs exported by NFlow are simulated by OMSimulator, assembled in one SSP.
% Runs when NFLOW_XVAL_PYTHON names a Python with the OMSimulator package, or
% NFLOW_XVAL_OMSIMULATOR also gives the root of an OMSimulator 3 build.
%=============================================================================
py = getenv('NFLOW_XVAL_PYTHON');
oms = getenv('NFLOW_XVAL_OMSIMULATOR');
skip_testsuite(~__nflow_fmi_available__() || isempty(py), 'NFLOW_XVAL_PYTHON not set');
if ~isempty(oms)
  setenv('PYTHONPATH', [oms, '/lib']);
  setenv('PATH', [oms, '/bin', pathsep, getenv('PATH')]);
end
[st, msg] = system(['"', py, '" -c "import OMSimulator"']);
skip_testsuite(st ~= 0, 'OMSimulator not available');
wd = tempname();
mkdir(wd);

source = struct();
source.blocks = {...
  struct('id', 'k', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', 3)), ...
  struct('id', 'out', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'a'))};
source.connections = {struct('from', 'k', 'to', 'out', 'fromIndex', 0, 'toIndex', 0)};
source.sampleTime = 0.01; source.runtime = 3; source.variables = struct();

gain = struct();
gain.blocks = {...
  struct('id', 'in', 'type', 'Inport', 'inputs', 0, 'outputs', 1, 'params', struct('name', 'a')), ...
  struct('id', 'g', 'type', 'Gain', 'inputs', 1, 'outputs', 1, 'params', struct('Gain', 2)), ...
  struct('id', 'out', 'type', 'Outport', 'inputs', 1, 'outputs', 0, 'params', struct('name', 'b'))};
gain.connections = {...
  struct('from', 'in', 'to', 'g', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'g', 'to', 'out', 'fromIndex', 0, 'toIndex', 0)};
gain.sampleTime = 0.01; gain.runtime = 3; gain.variables = struct();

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

filewrite([wd, '/Source.nflow'], jsonencode(source));
filewrite([wd, '/Gain.nflow'], jsonencode(gain));
filewrite([wd, '/Oscillator.nflow'], jsonencode(osc));
components = struct('name', {'Source', 'Gain', 'Oscillator'}, ...
  'model', {[wd, '/Source.nflow'], [wd, '/Gain.nflow'], [wd, '/Oscillator.nflow']});
connections = struct('startElement', {'Source', 'Gain', 'Oscillator'}, ...
  'startConnector', {'a', 'b', 'x'}, 'endElement', {'Gain', '', ''}, 'endConnector', {'a', 'b', 'x'});
ssp = [wd, '/Exported.ssp'];
NFlow.ssp.compose(ssp, components, connections);

res = [wd, '/oms.csv'];
[st, msg] = system(['"', py, '" -m OMSimulator "', ssp, ...
  '" --mode cs --stopTime 3 --stepSize 0.01 --resultFile "', res, '"']);
assert_istrue(st == 0 && isfile(res), msg);

% The result columns are named after the system: find the two system outputs.
lines = strsplit(fileread(res), char(10));
names = strrep(strsplit(strtrim(lines{1}), ','), '"', '');
data = csvread(res, 1, 0);
t = data(:, 1);
b = data(:, find(strcmp(names, 'Exported.Exported.b'), 1));
x = data(:, find(strcmp(names, 'Exported.Exported.x'), 1));
assert_isapprox(b(end), 6, 1e-9);
% OMSimulator may use steps shorter than the model one: the output is then held.
assert_isapprox(x(end), cos(3), 1e-4);
% The system output is not set yet at the first instants.
assert_istrue(max(abs(x(t >= 0.01) - cos(t(t >= 0.01)))) < 2e-2);
rmdir(wd, 's');
%=============================================================================
