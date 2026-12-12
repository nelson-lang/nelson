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
% A Modelica component (text/x-modelica) becomes a modelica block with the
% declared ports and parameter values, and is exported back as a Modelica
% component. With OpenModelica available, the model runs: x(t) = exp(-k t).
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_sspimport_modelica'];
stage = [work, '/stage'];
mkdir([stage, '/resources']);
mo = sprintf(['model Decay\n  parameter Real k = 1;\n  output Real x(start = 1.0, fixed = true);\n', ...
  'equation\n  der(x) = -k * x;\nend Decay;\n']);
fid = fopen([stage, '/resources/Decay.mo'], 'wt');
fwrite(fid, mo);
fclose(fid);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="2.0" name="decay" ', NS, '>', newline, ...
  '<ssd:System name="decay">', ...
  '<ssd:Connectors><ssd:Connector name="y" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="M" source="resources/Decay.mo" type="text/x-modelica; path=Decay">', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Float64/></ssd:Connector>', ...
  '<ssd:Connector name="k" kind="parameter"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="2.0" name="p"><ssv:Parameters>', ...
  '<ssv:Parameter name="k"><ssv:Float64 value="2"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startElement="M" startConnector="x" endConnector="y"/></ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
sspFile = [work, '/decay.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources']}, [stage, '/']);
%=============================================================================
[p, report] = NFlow.ssp.import(sspFile, work);
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(any(strcmp({report.code}, 'modelicaComponent')));
m = jsondecode(fileread(p));
blocks = m.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
b = blocks{cellfun(@(x) strcmp(x.type, 'modelica'), blocks)};
assert_isequal(b.params.modelName, 'Decay');
assert_istrue(endsWith(b.params.file, 'resources/Decay.mo'));
assert_istrue(isfile(b.params.file));
assert_isequal(b.params.outputNames, {'x'});
assert_isequal(b.params.parameterValues.k, 2);
%=============================================================================
% Export: a Modelica component again, with its file and parameter value.
[e2, report] = NFlow.ssp.export(p, [work, '/decay2.ssp'], 'SSPVersion', '2.0');
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(NFlow.ssp.validate(e2));
s = NFlow.ssp.read(e2);
assert_istrue(any(strcmp(s.resources, 'resources/Decay.mo')));
c = s.ssd.system.elements(1);
assert_isequal(c.name, 'M');
assert_istrue(startsWith(c.type, 'text/x-modelica'));
assert_istrue(contains(c.type, 'path=Decay'));
assert_isequal(c.source, 'resources/Decay.mo');
v = c.parameterBindings(1).values.parameters(1);
assert_isequal(v.name, 'k');
assert_isequal(str2double(v.type.text), 2);
q = NFlow.ssp.import(e2, work, 'Name', 'decay_back', 'Embedded', false);
m2 = jsondecode(fileread(q));
blocks = m2.blocks;
if ~iscell(blocks)
  blocks = num2cell(blocks);
end
assert_isequal(blocks{cellfun(@(x) strcmp(x.type, 'modelica'), blocks)}.params.modelName, 'Decay');
%=============================================================================
% The model runs when OpenModelica is available.
info = NFlow.modelica.info();
if info.capable
  out = sim(p);
  y = out.logsout(find(strcmp({out.logsout.name}, 'y'), 1)).values;
  assert_istrue(abs(y(end) - exp(-2)) < 2e-2);
end
%=============================================================================
% The expansion of a Modelica block keeps its port names and parameter values,
% also inside a subsystem: a stand-in compiler gives the Dahlquist FMU
% (dx/dt = -k x, forward Euler with h = 0.1).
stub = [work, '/stub'];
mkdir([stub, '/+NFlow/+modelica']);
fid = fopen([stub, '/+NFlow/+modelica/toFmu.m'], 'wt');
fwrite(fid, sprintf(['function fmu = toFmu(varargin)\n', ...
  '  fmu = [modulepath(''nflow_fmi'', ''root''), ''/examples/Dahlquist.fmu''];\nend\n']));
fclose(fid);
addpath(stub);
doc = ['{"blocks":[{"id":"S","type":"SubSystem","inputs":0,"outputs":0,"params":{"name":"S",', ...
  '"subsystem":{"blocks":[{"id":"M","type":"modelica","inputs":0,"outputs":1,"params":{"source":"",', ...
  '"file":"Decay.mo","modelName":"Decay","outputNames":["x"],"parameterValues":{"a.b":3}}}],', ...
  '"connections":[]}}}],"connections":[]}'];
txt = NFlow.internal.expandModelica(doc);
assert_istrue(contains(txt, '"a.b":3'));
assert_istrue(~contains(txt, '"type":"modelica"'));
d = jsondecode(txt);
inner = d.blocks.params.subsystem.blocks;
assert_isequal(inner.type, 'fmu');
assert_istrue(endsWith(inner.params.path, 'Dahlquist.fmu'));
assert_isequal(inner.params.outputNames, {'x'});
if ~info.capable
  out = sim(p);
  y = out.logsout(find(strcmp({out.logsout.name}, 'y'), 1)).values;
  assert_istrue(abs(y(end) - 0.8^10) < 1e-9);
end
rmpath(stub);
%=============================================================================
rmdir(work, 's');
%=============================================================================
