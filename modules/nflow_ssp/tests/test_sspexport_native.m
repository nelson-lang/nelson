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
% <--C CPP COMPILER REQUIRED-->
%=============================================================================
% NFlow.ssp.export of NFlow blocks: a model made of NFlow blocks only is one FMI 3.0
% component whose Inports and Outports are the system connectors; in a model
% with FMU components, a subsystem of NFlow blocks becomes an FMU component.
%=============================================================================
fmiReady = false;
try
  fmiReady = __nflow_fmi_available__();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_sspexport_native'];
mkdir(work);
%=============================================================================
% Constant 4 -> Gain 2 -> Outport y.
c = struct('id', 'c', 'type', 'constant', 'inputs', 0, 'outputs', 1, 'x', 60, 'y', 80, ...
  'params', struct('Value', 4));
g = struct('id', 'g', 'type', 'gain', 'inputs', 1, 'outputs', 1, 'x', 220, 'y', 80, ...
  'params', struct('Gain', 2));
y = struct('id', 'yo', 'type', 'labelSink', 'inputs', 1, 'outputs', 0, 'x', 380, 'y', 80, ...
  'params', struct('GotoTag', 'y'));
model = struct('name', 'Arith', 'blocks', {{c, g, y}}, ...
  'connections', {{struct('from', 'c', 'fromIndex', 0, 'to', 'g', 'toIndex', 0), ...
  struct('from', 'g', 'fromIndex', 0, 'to', 'yo', 'toIndex', 0)}}, ...
  'sampleTime', 0.1, 'runtime', 1, 'solver', 'discrete', 'variables', struct());
file = [work, '/Arith.nflow'];
fid = fopen(file, 'wt');
fwrite(fid, jsonencode(model));
fclose(fid);
[e, report] = NFlow.ssp.export(file, [work, '/Arith.ssp']);
assert_istrue(any(strcmp({report.code}, 'modelAsFmu')));
s = NFlow.ssp.read(e);
sys = s.ssd.system;
assert_isequal(sys.name, 'Arith');
assert_isequal(numel(sys.elements), 1);
assert_isequal(sys.elements(1).source, 'resources/Arith.fmu');
assert_isequal({sys.connectors.name}, {'y'});
assert_isequal(sys.connectors(1).kind, 'output');
assert_isequal(sys.connections(1).startElement, 'Arith');
assert_isequal(s.ssd.defaultExperiment.stopTime, 1);
out = sim(NFlow.ssp.import(e, work, 'Name', 'Arith_back'));
v = out.logsout(find(strcmp({out.logsout.name}, 'y'), 1)).values;
assert_istrue(abs(v(end) - 8) < 1e-9);
%=============================================================================
% Dahlquist FMU (x(0) = 1, k = 1) -> subsystem (Gain 2) -> To Workspace z.
fmu = [work, '/Dahlquist.fmu'];
copyfile([modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], fmu);
d = struct('id', 'D', 'type', 'fmu', 'inputs', 0, 'outputs', 1, 'x', 60, 'y', 80, ...
  'params', struct('path', fmu, 'outputNames', {{'x'}}));
inner = struct();
inner.blocks = {struct('id', 'in', 'type', 'labelSource', 'inputs', 0, 'outputs', 1, 'x', 40, 'y', 40, ...
  'params', struct('GotoTag', 'u', 'isExternalPort', true, 'Port', 1)), ...
  struct('id', 'g', 'type', 'gain', 'inputs', 1, 'outputs', 1, 'x', 160, 'y', 40, 'params', struct('Gain', 2)), ...
  struct('id', 'out', 'type', 'labelSink', 'inputs', 1, 'outputs', 0, 'x', 280, 'y', 40, ...
  'params', struct('GotoTag', 'v', 'isExternalPort', true, 'Port', 1))};
inner.connections = {struct('from', 'in', 'fromIndex', 0, 'to', 'g', 'toIndex', 0), ...
  struct('from', 'g', 'fromIndex', 0, 'to', 'out', 'toIndex', 0)};
inner.externalInputs = {struct('id', 'in', 'name', 'u')};
inner.externalOutputs = {struct('id', 'out', 'name', 'v')};
sub = struct('id', 'Twice', 'type', 'subsystem', 'inputs', 1, 'outputs', 1, 'x', 220, 'y', 80, ...
  'params', struct('name', 'Twice', 'subsystem', inner));
z = struct('id', 'tw', 'type', 'toWorkspace', 'inputs', 1, 'outputs', 0, 'x', 380, 'y', 80, ...
  'params', struct('VariableName', 'z'));
mixed = struct('name', 'Mixed', 'blocks', {{d, sub, z}}, ...
  'connections', {{struct('from', 'D', 'fromIndex', 0, 'to', 'Twice', 'toIndex', 0), ...
  struct('from', 'Twice', 'fromIndex', 0, 'to', 'tw', 'toIndex', 0)}}, ...
  'sampleTime', 0.01, 'runtime', 1, 'solver', 'discrete', 'variables', struct());
file = [work, '/Mixed.nflow'];
fid = fopen(file, 'wt');
fwrite(fid, jsonencode(mixed));
fclose(fid);
[e, report] = NFlow.ssp.export(file, [work, '/Mixed.ssp'], 'Embed', false);
assert_istrue(any(strcmp({report.code}, 'subsystemAsFmu')));
sys = NFlow.ssp.read(e).ssd.system;
names = {sys.elements.name};
assert_isequal(sort(names), {'D', 'Twice'});
tw = sys.elements(strcmp(names, 'Twice'));
assert_isequal(tw.source, 'resources/Twice.fmu');
assert_istrue(all(ismember({'u', 'v'}, {tw.connectors.name})));
assert_isequal({sys.connectors.name}, {'z'});
starts = strcat({sys.connections.startElement}, '.', {sys.connections.startConnector});
assert_istrue(any(strcmp(starts, 'D.x')));
assert_istrue(any(strcmp(starts, 'Twice.v')));
% The exported package runs like the model; the coupling of two components
% delays the signal by at most one step of the FMU (forward Euler, h = 0.1,
% so x is 0.9^n).
out = sim(file);
w = out.logsout(find(strcmp({out.logsout.name}, 'z'), 1)).values;
out = sim(NFlow.ssp.import(e, work, 'Name', 'Mixed_back'));
v = out.logsout(find(strcmp({out.logsout.name}, 'z'), 1)).values;
assert_istrue(v(end) >= w(end) - 1e-9);
assert_istrue(v(end) <= w(end) / 0.9 + 1e-9);
%=============================================================================
% Two lag models in a feedback loop (u -> y = lag(u)): composed with
% NFlow.ssp.compose, the import enables iterative coupling; the coupling settings
% of the model go through SSP.
lag = struct('name', 'Lag', 'blocks', {{ ...
  struct('id', 'u', 'type', 'labelSource', 'inputs', 0, 'outputs', 1, 'x', 40, 'y', 40, ...
  'params', struct('GotoTag', 'u', 'isExternalPort', true)), ...
  struct('id', 's', 'type', 'sum', 'inputs', 2, 'outputs', 1, 'x', 140, 'y', 40, ...
  'params', struct('Inputs', '+-')), ...
  struct('id', 'ig', 'type', 'integrator', 'inputs', 1, 'outputs', 1, 'x', 240, 'y', 40, ...
  'params', struct('InitialCondition', 1)), ...
  struct('id', 'y', 'type', 'labelSink', 'inputs', 1, 'outputs', 0, 'x', 340, 'y', 40, ...
  'params', struct('GotoTag', 'y', 'isExternalPort', true))}}, ...
  'connections', {{struct('from', 'u', 'fromIndex', 0, 'to', 's', 'toIndex', 0), ...
  struct('from', 'ig', 'fromIndex', 0, 'to', 's', 'toIndex', 1), ...
  struct('from', 's', 'fromIndex', 0, 'to', 'ig', 'toIndex', 0), ...
  struct('from', 'ig', 'fromIndex', 0, 'to', 'y', 'toIndex', 0)}}, ...
  'sampleTime', 0.01, 'runtime', 1, 'solver', 'discrete', 'variables', struct());
lagFile = [work, '/Lag.nflow'];
fid = fopen(lagFile, 'wt');
fwrite(fid, jsonencode(lag));
fclose(fid);
components = struct('name', {'A', 'B'}, 'model', {lagFile, lagFile});
connections = struct('startElement', {'A', 'B', 'A'}, 'startConnector', {'y', 'y', 'y'}, ...
  'endElement', {'B', 'A', ''}, 'endConnector', {'u', 'u', 'yA'});
loopSsp = NFlow.ssp.compose([work, '/Loop.ssp'], components, connections);
[q, report] = NFlow.ssp.import(loopSsp, work, 'Name', 'Loop');
assert_istrue(any(strcmp({report.code}, 'iterativeCoupling')));
m = jsondecode(fileread(q));
assert_isequal(m.iterativeCoupling, true);
out = sim(q);
assert_istrue(~isempty(out.logsout(find(strcmp({out.logsout.name}, 'yA'), 1)).values));
% Coupling settings written by the export and read back by the import.
txt = strrep(fileread(q), '"iterativeCoupling":true', ...
  '"iterativeCoupling":true,"couplingMethod":"newton","couplingMaxIter":5');
fid = fopen(q, 'wt');
fwrite(fid, txt);
fclose(fid);
e = NFlow.ssp.export(q, [work, '/Loop2.ssp'], 'Embed', false);
ssdText = fileread([NFlow.ssp.read(e).directory, '/SystemStructure.ssd']);
assert_istrue(contains(ssdText, 'iterativeCoupling="true"'));
assert_istrue(contains(ssdText, 'couplingMethod="newton"'));
m = jsondecode(fileread(NFlow.ssp.import(e, work, 'Name', 'Loop2')));
assert_isequal(m.couplingMethod, 'newton');
assert_isequal(m.couplingMaxIter, 5);
%=============================================================================
rmdir(work, 's');
%=============================================================================
