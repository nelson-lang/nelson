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
% NFlow.ssp.import without component models: system ports, transformations, unit
% conversions, parameters, experiment, simulation settings, nested systems,
% placeholders, strict mode and packages. Each signal path starts at a root
% input, which reads 0 when the model runs on its own.
%=============================================================================
D = [modulepath('nflow_ssp'), '/tests/'];
work = [tempname(), '_sspimport'];
mkdir(work);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
%=============================================================================
% A system whose connections carry a unit conversion, a linear transformation
% and a mapping; a parameter connector drives an output.
xml = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="xf" ', NS, '>', newline, ...
  '<ssd:System name="xf">', newline, ...
  '<ssd:Connectors>', newline, ...
  '<ssd:Connector name="u" kind="input"><ssc:Real unit="degC"/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yK" kind="output"><ssc:Real unit="K"/></ssd:Connector>', newline, ...
  '<ssd:Connector name="u2" kind="input"><ssc:Real/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yLin" kind="output"><ssc:Real/></ssd:Connector>', newline, ...
  '<ssd:Connector name="u3" kind="input"><ssc:Real/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yMap" kind="output"><ssc:Real/></ssd:Connector>', newline, ...
  '<ssd:Connector name="k" kind="parameter"><ssc:Real/></ssd:Connector>', newline, ...
  '<ssd:Connector name="yPar" kind="output"><ssc:Real/></ssd:Connector>', newline, ...
  '</ssd:Connectors>', newline, ...
  '<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="1.0" name="p"><ssv:Parameters>', ...
  '<ssv:Parameter name="k"><ssv:Real value="2.5"/></ssv:Parameter>', ...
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
  '<ssd:Enumerations><ssc:Enumeration name="Mode"><ssc:Item name="Off" value="0"/><ssc:Item name="On" value="1"/></ssc:Enumeration></ssd:Enumerations>', newline, ...
  '<ssd:Units>', newline, ...
  '<ssc:Unit name="K"><ssc:BaseUnit K="1"/></ssc:Unit>', newline, ...
  '<ssc:Unit name="degC"><ssc:BaseUnit K="1" offset="273.15"/></ssc:Unit>', newline, ...
  '</ssd:Units>', newline, ...
  '<ssd:DefaultExperiment startTime="1" stopTime="3"/>', newline, ...
  '<ssd:Annotations><ssc:Annotation type="org.nelson.nflow">', ...
  '<nf:Simulation xmlns:nf="urn:org.nelson.nflow:ssp" solver="discrete" sampleTime="0.05"/>', ...
  '</ssc:Annotation></ssd:Annotations>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
xfFile = [work, '/xf.ssd'];
fid = fopen(xfFile, 'wt');
fwrite(fid, xml);
fclose(fid);
[p, report] = NFlow.ssp.import(xfFile, work);
assert_isequal(p, fullfile(work, 'xf.nflow'));
assert_istrue(isfile(p));
m = jsondecode(fileread(p));
assert_isequal(m.format, 'nflow-3');
assert_isequal(m.name, 'xf');
assert_isequal(m.startTime, 1);
assert_isequal(m.runtime, 3);
assert_isequal(m.solver, 'discrete');
assert_isequal(m.sampleTime, 0.05);
assert_isequal(m.metadata.ssp.version, '1.0');
assert_isequal(m.metadata.ssp.systemName, 'xf');
prm = m.parameters;
if iscell(prm)
  prm = prm{1};
end
assert_isequal(prm(1).name, 'k');
assert_isequal(prm(1).value, 2.5);
assert_isequal(prm(1).dataType, 'double');
assert_isequal(m.enumTypes(1).name, 'Mode');
assert_isequal(numel(m.enumTypes(1).literals), 2);
ids = cell(1, numel(m.blocks));
types = cell(1, numel(m.blocks));
for i = 1:numel(m.blocks)
  b = NFlow.cellOrArrayElement(m.blocks, i);
  ids{i} = b.id;
  types{i} = b.type;
end
assert_isequal(sum(strcmp(types, 'Inport')), 3);
assert_isequal(sum(strcmp(types, 'Outport')), 4);
assert_isequal(sum(strcmp(types, 'ToWorkspace')), 4);
b = NFlow.cellOrArrayElement(m.blocks, find(strcmp(ids, 'u'), 1));
assert_isequal(b.params.Unit, 'degC');
assert_isequal(b.params.Port, 1);
assert_isequal(b.params.DataType, 'double');
b = NFlow.cellOrArrayElement(m.blocks, find(strcmp(ids, 'ssp_unit'), 1));
assert_isequal(b.type, 'UnitConversion');
assert_isequal(b.params.sspRole, 'UnitConversion');
assert_isequal(b.params.InputUnit, 'degC');
assert_isequal(b.params.OutputUnit, 'K');
b = NFlow.cellOrArrayElement(m.blocks, find(strcmp(ids, 'ssp_gain'), 1));
assert_isequal(b.params.Gain, 2);
assert_isequal(b.params.sspRole, 'LinearTransformation');
b = NFlow.cellOrArrayElement(m.blocks, find(strcmp(ids, 'ssp_mapping'), 1));
assert_isequal(b.type, 'Lookup_n-D');
assert_isequal(b.params.NumberOfTableDimensions, 1);
assert_isequal(b.params.BreakpointsForDimension1(:)', [0, 1]);
assert_isequal(b.params.Table(:)', [5, 7]);
assert_isequal(b.params.InterpMethod, 'Nearest');
codes = {report.code};
assert_istrue(any(strcmp(codes, 'unitConversion')));
assert_istrue(any(strcmp(codes, 'linearTransformation')));
assert_istrue(any(strcmp(codes, 'mappingTransformation')));
assert_istrue(~any(strcmp({report.level}, 'error')));
% The imported model runs: 0 degC = 273.15 K, 2 * 0 + 1, map(0) = 5, k = 2.5.
out = sim(p);
names = {out.logsout.name};
expected = struct('name', {'yK', 'yLin', 'yMap', 'yPar'}, 'value', {273.15, 1, 5, 2.5});
for i = 1:numel(expected)
  idx = find(strcmp(names, expected(i).name), 1);
  assert_istrue(~isempty(idx));
  v = out.logsout(idx).values;
  assert_istrue(abs(v(end) - expected(i).value) < 1e-9);
  t = out.logsout(idx).time;
  assert_istrue(abs(t(1) - 1) < 1e-12);
  assert_istrue(abs(t(end) - 3) < 1e-9);
end
% The import is exact: strict mode accepts it.
p2 = NFlow.ssp.import(xfFile, work, 'Strict', true, 'Name', 'xf strict');
assert_isequal(p2, fullfile(work, 'xf_strict.nflow'));
%=============================================================================
% SSP 2.0: a nested system, port attributes and connectors without kind.
[p, report] = NFlow.ssp.import([D, 'data/v2_mappable.ssd'], work);
m = jsondecode(fileread(p));
assert_isequal(m.metadata.ssp.version, '2.0');
assert_isequal(m.runtime, 2);
inner = [];
ids = {};
for i = 1:numel(m.blocks)
  b = NFlow.cellOrArrayElement(m.blocks, i);
  ids{end + 1} = b.id;
  if strcmp(b.type, 'SubSystem')
    inner = b;
  end
end
assert_istrue(all(ismember({'u', 'y', 'out_y', 'free', 'inner'}, ids)));
assert_isequal(inner.params.name, 'inner');
assert_istrue(isfield(inner.params, 'subsystem'));
assert_istrue(any(strcmp({report.code}, 'unspecifiedConnector')));
out = sim(p);
assert_istrue(any(strcmp({out.logsout.name}, 'y')));
%=============================================================================
% Strict mode refuses an import with losses, and writes nothing.
target = fullfile(work, 'lossy_strict.nflow');
try
  NFlow.ssp.import([D, 'data/v2_lossy.ssd'], work, 'Strict', true, 'Name', 'lossy_strict');
  error('NFlow.ssp.import:test', 'strict mode accepted a lossy import');
catch e
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:importNotExact');
  assert_istrue(contains(e.message, 'undrivenOutput') || contains(e.message, 'not connected'));
end
assert_istrue(~isfile(target));
%=============================================================================
% Components whose model is missing become empty subsystems with their ports;
% the linear transformation between them is kept.
[p, report] = NFlow.ssp.import([D, 'corpus/libcosim/linear_transformation/SystemStructure.ssd'], work);
m = jsondecode(fileread(p));
found = struct('placeholder', 0, 'gain', 0, 'bias', 0);
for i = 1:numel(m.blocks)
  b = NFlow.cellOrArrayElement(m.blocks, i);
  if strcmp(b.type, 'SubSystem') && isfield(b.params, 'sspPlaceholder') && b.params.sspPlaceholder
    found.placeholder = found.placeholder + 1;
  elseif strcmp(b.type, 'Gain')
    assert_isequal(b.params.Gain, 1.3);
    found.gain = found.gain + 1;
  elseif strcmp(b.type, 'Bias')
    assert_isequal(b.params.Bias, 50);
    found.bias = found.bias + 1;
  end
end
assert_isequal([found.placeholder, found.gain, found.bias], [2, 1, 1]);
missing = report(strcmp({report.code}, 'missingSource'));
assert_isequal(numel(missing), 2);
assert_isequal(missing(1).level, 'error');
assert_isequal(missing(1).where, 'test-linear-transformation.identity1');
%=============================================================================
% A DefaultExperiment without stop time runs 10 s from its start time.
[p, report] = NFlow.ssp.import([D, 'corpus/ecos/quarter_truck/SystemStructure.ssd'], work);
m = jsondecode(fileread(p));
assert_isequal(m.startTime, 10);
assert_isequal(m.runtime, 20);
assert_istrue(any(strcmp({report.code}, 'noStopTime')));
%=============================================================================
% Element names that are not valid identifiers, a component without source
% and a package whose system refers to a nested description.
stage = [work, '/pkg'];
mkdir([stage, '/resources']);
sub = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="sub" ', NS, '>', ...
  '<ssd:System name="sub"><ssd:Connectors>', ...
  '<ssd:Connector name="a" kind="input"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="b" kind="output"><ssc:Real/></ssd:Connector>', ...
  '</ssd:Connectors><ssd:Connections>', ...
  '<ssd:Connection startConnector="a" endConnector="b"><ssc:LinearTransformation factor="3"/></ssd:Connection>', ...
  '</ssd:Connections></ssd:System></ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/resources/sub.ssd'], 'wt');
fwrite(fid, sub);
fclose(fid);
top = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="top" ', NS, '>', ...
  '<ssd:System name="top"><ssd:Connectors>', ...
  '<ssd:Connector name="r" kind="output"><ssc:Real/></ssd:Connector>', ...
  '</ssd:Connectors><ssd:Elements>', ...
  '<ssd:Component name="a b" source="resources/sub.ssd" type="application/x-ssp-definition"/>', ...
  '<ssd:Component name="a_b"><ssd:Connectors><ssd:Connector name="o" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors></ssd:Component>', ...
  '</ssd:Elements><ssd:Connections>', ...
  '<ssd:Connection startElement="a_b" startConnector="o" endElement="a b" endConnector="a"/>', ...
  '<ssd:Connection startElement="a b" startConnector="b" endConnector="r"/>', ...
  '</ssd:Connections></ssd:System></ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, top);
fclose(fid);
sspFile = [work, '/nested.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources']}, [stage, '/']);
outDir = [work, '/nested_out'];
[p, report] = NFlow.ssp.import(sspFile, outDir);
assert_isequal(p, fullfile(outDir, 'nested.nflow'));
assert_istrue(isfolder(fullfile(outDir, 'nested_resources')));
assert_istrue(isfile(fullfile(outDir, 'nested_resources', 'resources', 'sub.ssd')));
m = jsondecode(fileread(p));
ids = {};
for i = 1:numel(m.blocks)
  ids{end + 1} = NFlow.cellOrArrayElement(m.blocks, i).id;
end
assert_istrue(any(strcmp(ids, 'a_b')));
assert_istrue(any(strcmp(ids, 'a_b_2')));
assert_isequal(numel(unique(ids)), numel(ids));
nameMap = m.metadata.ssp.names;
sspNames = arrayfun(@(x) x.ssp, nameMap, 'UniformOutput', false);
assert_istrue(any(strcmp(sspNames, 'top.a b')));
assert_istrue(any(strcmp({report.code}, 'componentWithoutSource')));
out = sim(p);
idx = find(strcmp({out.logsout.name}, 'r'), 1);
assert_istrue(~isempty(idx));
assert_isequal(out.logsout(idx).values(end), 0);
%=============================================================================
% Errors.
try
  NFlow.ssp.import([work, '/does_not_exist.ssp']);
  error('NFlow.ssp.import:test', 'a missing file was accepted');
catch e
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:fileNotFound');
end
try
  NFlow.ssp.import(xfFile, work, 'Colour', 'red');
  error('NFlow.ssp.import:test', 'an unknown option was accepted');
catch e
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:invalidOption:unknown');
end
try
  NFlow.ssp.import(xfFile, work, 'Implementation', 'Any');
  error('NFlow.ssp.import:test', 'an invalid implementation was accepted');
catch e
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:invalidOption:implementation');
end
%=============================================================================
rmdir(work, 's');
%=============================================================================
