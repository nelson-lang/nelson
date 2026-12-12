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
% NFlow.ssp.export with FMU components: a package of the bundled Dahlquist FMU
% (dx/dt = -k x, x(0) = 1) is imported, then exported as SSP 2.0 and 1.0. The
% FMU is written once, the parameter values of each component go to an .ssv
% file, the nested system and the Model Exchange interface are kept, and the
% exported package runs to the same results. The embedded model is given back
% by NFlow.ssp.import while the structure of the package is unchanged.
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_sspimport_fmu'];
stage = [work, '/stage'];
mkdir([stage, '/resources']);
copyfile([modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], [stage, '/resources/Dahlquist.fmu']);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="decay" ', NS, '>', newline, ...
  '<ssd:System name="decay">', newline, ...
  '<ssd:Connectors>', ...
  '<ssd:Connector name="x1" kind="output"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="x2" kind="output"><ssc:Real/></ssd:Connector>', ...
  '</ssd:Connectors>', newline, ...
  '<ssd:ParameterBindings><ssd:ParameterBinding prefix="D1."><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="1.0" name="fast"><ssv:Parameters>', ...
  '<ssv:Parameter name="k"><ssv:Real value="3"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>', newline, ...
  '<ssd:Elements>', newline, ...
  '<ssd:Component name="D1" source="resources/Dahlquist.fmu" type="application/x-fmu-sharedlibrary">', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="k" kind="parameter"><ssc:Real/></ssd:Connector></ssd:Connectors></ssd:Component>', newline, ...
  '<ssd:System name="Sub">', ...
  '<ssd:Connectors><ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="D2" source="resources/Dahlquist.fmu" type="application/x-fmu-sharedlibrary" implementation="ModelExchange">', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:ParameterBindings><ssd:ParameterBinding source="resources/slow.ssv">', ...
  '<ssd:ParameterMapping source="resources/slow.ssm"/></ssd:ParameterBinding></ssd:ParameterBindings>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startElement="D2" startConnector="x" endConnector="y"/></ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '</ssd:Elements>', newline, ...
  '<ssd:Connections>', ...
  '<ssd:Connection startElement="D1" startConnector="x" endConnector="x1"/>', ...
  '<ssd:Connection startElement="Sub" startConnector="y" endConnector="x2"/>', ...
  '</ssd:Connections>', newline, ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
ssv = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssv:ParameterSet version="1.0" name="slow" xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues">', ...
  '<ssv:Parameters><ssv:Parameter name="rate"><ssv:Real value="0.5"/></ssv:Parameter></ssv:Parameters>', ...
  '</ssv:ParameterSet>', newline];
fid = fopen([stage, '/resources/slow.ssv'], 'wt');
fwrite(fid, ssv);
fclose(fid);
ssm = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssm:ParameterMapping version="1.0" xmlns:ssm="http://ssp-standard.org/SSP1/SystemStructureParameterMapping">', ...
  '<ssm:MappingEntry source="rate" target="k"/>', ...
  '</ssm:ParameterMapping>', newline];
fid = fopen([stage, '/resources/slow.ssm'], 'wt');
fwrite(fid, ssm);
fclose(fid);
sspFile = [work, '/decay.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources']}, [stage, '/']);
[p, ~] = NFlow.ssp.import(sspFile, work);
%=============================================================================
% SSP 2.0 export.
[e2, report] = NFlow.ssp.export(p, [work, '/decay2.ssp'], 'SSPVersion', '2.0');
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(any(strcmp({report.code}, 'embeddedModel')));
assert_istrue(NFlow.ssp.validate(e2));
s = NFlow.ssp.read(e2);
assert_isequal(s.version, '2.0');
res = sort(s.resources);
assert_isequal(res, sort({'SystemStructure.ssd', 'resources/Dahlquist.fmu', 'resources/D1.ssv', ...
  'resources/D2.ssv', 'extra/org.nelson.nflow/decay.nflow', 'extra/org.nelson.nflow/manifest.json'}));
sys = s.ssd.system;
d1 = sys.elements(strcmp({sys.elements.name}, 'D1'));
assert_isequal(d1.kind, 'Component');
assert_isequal(d1.source, 'resources/Dahlquist.fmu');
assert_isequal(d1.implementation, 'CoSimulation');
c = d1.connectors(strcmp({d1.connectors.name}, 'x'));
assert_isequal(c.kind, 'output');
assert_isequal(c.type.name, 'Float64');
assert_isequal(d1.parameterBindings(1).source, 'resources/D1.ssv');
assert_isequal(d1.parameterBindings(1).values.parameters(1).name, 'k');
sub = sys.elements(strcmp({sys.elements.name}, 'Sub'));
assert_isequal(sub.kind, 'System');
d2 = sub.system.elements(1);
assert_isequal(d2.name, 'D2');
assert_isequal(d2.source, 'resources/Dahlquist.fmu');
assert_isequal(d2.implementation, 'ModelExchange');
v = d2.parameterBindings(1).values.parameters(1);
assert_isequal(v.name, 'k');
assert_isequal(v.type.name, 'Float64');
assert_isequal(str2double(v.type.text), 0.5);
assert_isequal(numel(sys.connections), 2);
manifest = jsondecode(fileread([s.directory, '/extra/org.nelson.nflow/manifest.json']));
assert_isequal(manifest.model, 'decay.nflow');
embedded = fileread([s.directory, '/extra/org.nelson.nflow/decay.nflow']);
assert_istrue(contains(embedded, 'nflow-ssp-resource:/resources/Dahlquist.fmu'));
assert_istrue(~contains(embedded, strrep(work, '\', '/')));
%=============================================================================
% The exported package imports to the same results: x1 = exp(-3 t),
% x2 = exp(-t / 2).
q = NFlow.ssp.import(e2, work, 'Name', 'decay2_back');
out = sim(q);
names = {out.logsout.name};
x1 = out.logsout(find(strcmp(names, 'x1'), 1)).values;
x2 = out.logsout(find(strcmp(names, 'x2'), 1)).values;
assert_istrue(x1(end) > 0 && x1(end) < 0.1);
assert_istrue(abs(x2(end) - exp(-0.5)) < 1e-3);
%=============================================================================
% SSP 1.0 export (the version of the imported package is the default).
e1 = NFlow.ssp.export(p, [work, '/decay1.ssp'], 'Embed', false);
s1 = NFlow.ssp.read(e1);
assert_isequal(s1.version, '1.0');
assert_istrue(~any(startsWith(s1.resources, 'extra/')));
out = sim(NFlow.ssp.import(e1, work, 'Name', 'decay1_back'));
names = {out.logsout.name};
x2 = out.logsout(find(strcmp(names, 'x2'), 1)).values;
assert_istrue(abs(x2(end) - exp(-0.5)) < 1e-3);
%=============================================================================
% The embedded model comes back unchanged, with its FMU paths in the copy of
% the package.
[q, report] = NFlow.ssp.import(e2, work, 'Name', 'decay_embedded', 'Embedded', true);
assert_isequal(report(end).code, 'embeddedModel');
original = jsondecode(fileread(p));
back = jsondecode(fileread(q));
assert_isequal(numel(back.blocks), numel(original.blocks));
for i = 1:numel(back.blocks)
  b = NFlow.cellOrArrayElement(back.blocks, i);
  if strcmp(b.id, 'D1')
    assert_isequal(b.params.parameterValues.k, 3);
    assert_istrue(isfile(b.params.path));
    assert_istrue(contains(strrep(b.params.path, '\', '/'), 'decay_embedded_resources/resources/Dahlquist.fmu'));
  end
end
out = sim(q);
names = {out.logsout.name};
x2 = out.logsout(find(strcmp(names, 'x2'), 1)).values;
assert_istrue(abs(x2(end) - exp(-0.5)) < 1e-3);
%=============================================================================
% A package whose structure was changed after the export is imported from its
% description.
changed = [work, '/changed'];
mkdir(changed);
unzip(e2, changed);
ssdFile = [changed, '/SystemStructure.ssd'];
txt = fileread(ssdFile);
txt = strrep(txt, 'stopTime="1"', 'stopTime="2"');
fid = fopen(ssdFile, 'wt');
fwrite(fid, txt);
fclose(fid);
changedSsp = [work, '/changed.ssp'];
zip(changedSsp, {[changed, '/SystemStructure.ssd'], [changed, '/resources'], [changed, '/extra']}, [changed, '/']);
[q, report] = NFlow.ssp.import(changedSsp, work, 'Embedded', true);
assert_istrue(any(strcmp({report.code}, 'embeddedModelOutdated')));
assert_isequal(jsondecode(fileread(q)).runtime, 2);
%=============================================================================
% The communication step of an FMU block (SampleTime 0.2 on a 0.01 s base
% step): the FMU advances by 0.2 s at each hit, so its output after the first
% hit is x(0.2) = 0.9^2 (forward Euler, h = 0.1). The step goes through SSP.
fmu = [work, '/resources_copy.fmu'];
copyfile([modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], fmu);
d = struct('id', 'D', 'type', 'fmu', 'inputs', 0, 'outputs', 1, 'x', 60, 'y', 80, ...
  'params', struct('path', fmu, 'outputNames', {{'x'}}, 'SampleTime', 0.2));
tw = struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, 'x', 220, 'y', 80, ...
  'params', struct('VariableName', 'x'));
stepModel = struct('name', 'step', 'blocks', {{d, tw}}, ...
  'connections', {{struct('from', 'D', 'fromIndex', 0, 'to', 'tw', 'toIndex', 0)}}, ...
  'sampleTime', 0.01, 'runtime', 1, 'solver', 'discrete', 'variables', struct());
stepFile = [work, '/step.nflow'];
fid = fopen(stepFile, 'wt');
fwrite(fid, jsonencode(stepModel));
fclose(fid);
out = sim(stepFile);
x = out.logsout(1).values;
assert_istrue(abs(x(2) - 0.81) < 1e-12);
assert_istrue(abs(x(20) - 0.81) < 1e-12);
assert_istrue(abs(x(22) - 0.9^4) < 1e-12);
e = NFlow.ssp.export(stepFile, [work, '/step.ssp'], 'Embed', false);
assert_istrue(contains(fileread([NFlow.ssp.read(e).directory, '/SystemStructure.ssd']), 'SampleTime="0.2"'));
q = NFlow.ssp.import(e, work, 'Name', 'step_back');
back = jsondecode(fileread(q));
for i = 1:numel(back.blocks)
  b = NFlow.cellOrArrayElement(back.blocks, i);
  if strcmp(b.type, 'fmu')
    assert_isequal(b.params.SampleTime, 0.2);
  end
end
out = sim(q);
x = out.logsout(find(strcmp({out.logsout.name}, 'x'), 1)).values;
assert_istrue(abs(x(2) - 0.81) < 1e-12);
%=============================================================================
rmdir(work, 's');
%=============================================================================
