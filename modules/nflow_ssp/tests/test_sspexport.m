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
% NFlow.ssp.export without component models: a description imported by NFlow.ssp.import is
% written back as SSP 1.0 and 2.0 with its connectors, units, transformations,
% parameters, experiment and simulation settings; the result imports and runs
% to the same values. Strict and tolerant conversion to SSP 1.0, .ssd targets,
% loaded models and errors.
%=============================================================================
work = [tempname(), '_sspexport'];
mkdir(work);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
xml = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="2.0" name="xf" description="transformations" ', NS, '>', newline, ...
  '<ssd:System name="xf">', newline, ...
  '<ssd:Connectors>', newline, ...
  '<ssd:Connector name="u" kind="input"><ssc:Float64 unit="degC"/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yK" kind="output"><ssc:Float64 unit="K"/></ssd:Connector>', newline, ...
  '<ssd:Connector name="u2" kind="input"><ssc:Float64/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yLin" kind="output"><ssc:Float64/></ssd:Connector>', newline, ...
  '<ssd:Connector name="u3" kind="input"><ssc:Float64/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yMap" kind="output"><ssc:Float64/></ssd:Connector>', newline, ...
  '<ssd:Connector name="k" kind="parameter"><ssc:Float64/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yPar" kind="output"><ssc:Float64/></ssd:Connector>', newline, ...
  '</ssd:Connectors>', newline, ...
  '<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="2.0" name="p"><ssv:Parameters>', ...
  '<ssv:Parameter name="k"><ssv:Float64 value="2.5"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>', newline, ...
  '<ssd:Connections>', newline, ...
  '<ssd:Connection startConnector="u" endConnector="yK"/>', newline, ...
  '<ssd:Connection startConnector="u2" endConnector="yLin"><ssc:LinearTransformation factor="2" offset="1"/></ssd:Connection>', newline, ...
  '<ssd:Connection startConnector="u3" endConnector="yMap"><ssc:IntegerMappingTransformation>', ...
  '<ssc:MapEntry source="0" target="5"/><ssc:MapEntry source="1" target="7"/>', ...
  '</ssc:IntegerMappingTransformation></ssd:Connection>', newline, ...
  '<ssd:Connection startConnector="k" endConnector="yPar"/>', newline, ...
  '</ssd:Connections>', newline, ...
  '</ssd:System>', newline, ...
  '<ssd:Units>', newline, ...
  '<ssc:Unit name="K"><ssc:BaseUnit K="1"/></ssc:Unit>', newline, ...
  '<ssc:Unit name="degC"><ssc:BaseUnit K="1" offset="273.15"/></ssc:Unit>', newline, ...
  '</ssd:Units>', newline, ...
  '<ssd:DefaultExperiment startTime="1" stopTime="3"/>', newline, ...
  '<ssd:Annotations>', ...
  '<ssc:Annotation type="org.nelson.nflow"><nf:Simulation xmlns:nf="urn:org.nelson.nflow:ssp" solver="discrete" sampleTime="0.05"/></ssc:Annotation>', ...
  '<ssc:Annotation type="com.example.tool"><ex:Note xmlns:ex="urn:example" text="kept"/></ssc:Annotation>', ...
  '</ssd:Annotations>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
xfFile = [work, '/xf.ssd'];
fid = fopen(xfFile, 'wt');
fwrite(fid, xml);
fclose(fid);
p = NFlow.ssp.import(xfFile, work);
%=============================================================================
% Export: the default version is the version of the imported description.
[e2, report] = NFlow.ssp.export(p, [work, '/xf2.ssp'], 'Embed', false);
assert_isequal(e2, fullfile(work, 'xf2.ssp'));
assert_istrue(isfile(e2));
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(NFlow.ssp.validate(e2));
s = NFlow.ssp.read(e2);
assert_isequal(s.version, '2.0');
assert_istrue(~any(startsWith(s.resources, 'extra/')));
doc = s.ssd;
assert_isequal(doc.name, 'xf');
assert_isequal(doc.description, 'transformations');
sys = doc.system;
names = {sys.connectors.name};
assert_isequal(names, {'u', 'u2', 'u3', 'yK', 'yLin', 'yMap', 'yPar', 'k'});
c = sys.connectors(strcmp(names, 'u'));
assert_isequal(c.kind, 'input');
assert_isequal(c.type.name, 'Float64');
assert_isequal(c.type.unit, 'degC');
c = sys.connectors(strcmp(names, 'k'));
assert_isequal(c.kind, 'parameter');
assert_isequal({doc.units.name}, {'K', 'degC'});
assert_isequal(doc.units(2).baseUnit.offset, 273.15);
% The unit conversion is implied by the connector units: no transformation.
ends = {sys.connections.endConnector};
cn = sys.connections(strcmp(ends, 'yK'));
assert_istrue(isempty(cn.transformation) || isempty(cn.transformation.kind));
cn = sys.connections(strcmp(ends, 'yLin'));
assert_isequal(cn.transformation.kind, 'Linear');
assert_isequal([cn.transformation.factor, cn.transformation.offset], [2, 1]);
cn = sys.connections(strcmp(ends, 'yMap'));
assert_isequal(cn.transformation.kind, 'Integer');
assert_isequal(numel(cn.transformation.entries), 2);
cn = sys.connections(strcmp(ends, 'yPar'));
assert_isequal(cn.startConnector, 'k');
assert_isequal(sys.parameterBindings(1).values.parameters(1).name, 'k');
assert_isequal(doc.defaultExperiment.startTime, 1);
assert_isequal(doc.defaultExperiment.stopTime, 3);
ssdText = fileread([s.directory, '/SystemStructure.ssd']);
assert_istrue(contains(ssdText, 'generationTool="Nelson NFlow"'));
assert_istrue(contains(ssdText, 'solver="discrete"'));
assert_istrue(contains(ssdText, 'sampleTime="0.05"'));
% Annotations of other tools are written back.
assert_istrue(contains(ssdText, 'type="com.example.tool"'));
assert_istrue(contains(ssdText, 'text="kept"'));
%=============================================================================
% The exported package imports and runs to the values of the original model:
% 0 degC = 273.15 K, 2 * 0 + 1, map(0) = 5, k = 2.5.
expected = struct('name', {'yK', 'yLin', 'yMap', 'yPar'}, 'value', {273.15, 1, 5, 2.5});
q = NFlow.ssp.import(e2, work, 'Name', 'xf2_back');
out = sim(q);
logged = {out.logsout.name};
for i = 1:numel(expected)
  v = out.logsout(find(strcmp(logged, expected(i).name), 1)).values;
  assert_istrue(abs(v(end) - expected(i).value) < 1e-9);
end
%=============================================================================
% SSP 1.0: Float64 becomes Real, and the 1.0 package runs the same way.
e1 = NFlow.ssp.export(p, [work, '/xf1.ssp'], 'SSPVersion', '1.0', 'Embed', false);
assert_istrue(NFlow.ssp.validate(e1));
s1 = NFlow.ssp.read(e1);
assert_isequal(s1.version, '1.0');
c = s1.ssd.system.connectors(strcmp({s1.ssd.system.connectors.name}, 'u'));
assert_isequal(c.type.name, 'Real');
assert_isequal(c.type.unit, 'degC');
out = sim(NFlow.ssp.import(e1, work, 'Name', 'xf1_back'));
logged = {out.logsout.name};
for i = 1:numel(expected)
  v = out.logsout(find(strcmp(logged, expected(i).name), 1)).values;
  assert_istrue(abs(v(end) - expected(i).value) < 1e-9);
end
%=============================================================================
% A description target (.ssd).
d = NFlow.ssp.export(p, [work, '/flat/xf.ssd']);
assert_istrue(isfile(d));
assert_istrue(NFlow.ssp.validate(d));
assert_isequal(NFlow.ssp.read(d).ssd.name, 'xf');
%=============================================================================
% A loaded model is exported by name; 'Name' sets the system name.
load_system(p);
e = NFlow.ssp.export('xf', [work, '/loaded.ssp'], 'Name', 'renamed', 'Embed', false);
assert_isequal(NFlow.ssp.read(e).ssd.system.name, 'renamed');
close_system('xf', 0);
%=============================================================================
% SSP 1.0 has no component without model: strict mode refuses it, tolerant
% mode drops what 1.0 cannot represent.
ph = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="2.0" name="ph" ', NS, '>', newline, ...
  '<ssd:System name="ph">', ...
  '<ssd:Connectors><ssd:Connector name="y" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements><ssd:Component name="Plant">', ...
  '<ssd:Connectors><ssd:Connector name="u" kind="input"><ssc:Float64/></ssd:Connector>', ...
  '<ssd:Connector name="x" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startElement="Plant" startConnector="x" endConnector="y"/></ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
phFile = [work, '/ph.ssd'];
fid = fopen(phFile, 'wt');
fwrite(fid, ph);
fclose(fid);
[pp, ~] = NFlow.ssp.import(phFile, work);
e = NFlow.ssp.export(pp, [work, '/ph2.ssp']);
plant = NFlow.ssp.read(e).ssd.system.elements(1);
assert_isequal(plant.name, 'Plant');
assert_isequal(plant.source, '');
assert_isequal({plant.connectors.name}, {'u', 'x'});
try
  NFlow.ssp.export(pp, [work, '/ph1.ssp'], 'SSPVersion', '1.0');
  error('NFlow.ssp.export:test', 'strict mode accepted a component without model');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_ssp:strictConversion');
end
assert_istrue(~isfile([work, '/ph1.ssp']));
[e, report] = NFlow.ssp.export(pp, [work, '/ph1.ssp'], 'SSPVersion', '1.0', 'Tolerant', true);
assert_istrue(isfile(e));
assert_isequal(NFlow.ssp.read(e).version, '1.0');
assert_istrue(~isempty(report));
%=============================================================================
% Errors.
try
  NFlow.ssp.export(p, [work, '/x.zip']);
  error('NFlow.ssp.export:test', 'unsupported extension accepted');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_ssp:unsupportedFile');
end
try
  NFlow.ssp.export(p, [work, '/x.ssp'], 'Unknown', 1);
  error('NFlow.ssp.export:test', 'unknown option accepted');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_ssp:invalidOption:unknown');
end
try
  NFlow.ssp.export(p, [work, '/x.ssp'], 'SSPVersion', '3.0');
  error('NFlow.ssp.export:test', 'unknown version accepted');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_ssp:invalidVersion');
end
try
  NFlow.ssp.export([work, '/missing.nflow'], [work, '/x.ssp']);
  error('NFlow.ssp.export:test', 'missing model accepted');
catch ex
  assert_isequal(ex.identifier, 'Nelson:nflow_ssp:modelNotFound');
end
%=============================================================================
% Typed model parameters become parameter connectors of their type, and come
% back as typed parameters.
prm = {struct('name', 'n', 'value', 3, 'dataType', 'int32', 'description', 'count'), ...
  struct('name', 'on', 'value', 1, 'dataType', 'boolean')};
doc = struct('format', 'nflow-3', 'name', 'typed', 'blocks', {{}}, 'connections', {{}}, ...
  'runtime', 1, 'sampleTime', 0.1, 'variables', sprintf('g = 9.81;\n'), 'parameters', {prm});
typedFile = [work, '/typed.nflow'];
fid = fopen(typedFile, 'w');
fwrite(fid, jsonencode(doc));
fclose(fid);
e = NFlow.ssp.export(typedFile, [work, '/typed.ssp'], 'SSPVersion', '2.0', 'Embed', false);
s = NFlow.ssp.read(e);
cons = s.ssd.system.connectors;
c = cons(strcmp({cons.name}, 'n'));
assert_isequal(c.kind, 'parameter');
assert_isequal(c.type.name, 'Int32');
assert_isequal(c.description, 'count');
c = cons(strcmp({cons.name}, 'on'));
assert_isequal(c.type.name, 'Boolean');
c = cons(strcmp({cons.name}, 'g'));
assert_isequal(c.type.name, 'Float64');
q = NFlow.ssp.import(e, work, 'Name', 'typed_back');
m = jsondecode(fileread(q));
names = cellfun(@(x) x.name, m.parameters, 'UniformOutput', false);
assert_isequal(sort(names(:)'), {'g', 'n', 'on'});
pn = m.parameters{strcmp(names, 'n')};
assert_isequal(pn.dataType, 'int32');
assert_isequal(pn.value, 3);
%=============================================================================
rmdir(work, 's');
%=============================================================================
