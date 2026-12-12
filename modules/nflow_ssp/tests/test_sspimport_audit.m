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
% Regression cases for SSP import and export: each description below was
% handled wrongly by the first SSP importer (experiment ignored, transformations
% and unit conversions lost, nested systems flattened, wrong parameter prefix,
% connections dropped without diagnostic, duplicate block identifiers, ...).
% The components are the FMI 3.0 Reference FMUs shipped in nflow_fmi/examples:
% Dahlquist (output x, parameter k, dx/dt = -k x) and Feedthrough.
%=============================================================================
skip_testsuite(~nelson.nflow.internal.fmiAvailable(), 'nflow_fmi runtime not available');
examples = [modulepath('nflow_fmi', 'root'), '/examples'];
work = [tempname(), '_sspimport_audit'];
mkdir(work);
copyfile([examples, '/Dahlquist.fmu'], [work, '/Dahlquist.fmu']);
copyfile([examples, '/Feedthrough.fmu'], [work, '/Feedthrough.fmu']);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
head = @(name) ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="2.0" name="', name, '" ', NS, '>', newline];
DAHL = @(name, extra) ['<ssd:Component name="', name, '" type="application/x-fmu-sharedlibrary" source="Dahlquist.fmu"', extra, '>', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>'];
FEED = ['<ssd:Component name="F" type="application/x-fmu-sharedlibrary" source="Feedthrough.fmu">', ...
  '<ssd:Connectors><ssd:Connector name="Float64_continuous_input" kind="input"><ssc:Float64/></ssd:Connector>', ...
  '<ssd:Connector name="Float64_continuous_output" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors></ssd:Component>'];
OUTY = '<ssd:Connectors><ssd:Connector name="y" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>';
%=============================================================================
% P01, P03: the DefaultExperiment sets the start and stop times.
% P01b: a system input becomes an Inport block wired to the component input.
% P08: the type of a system connector is kept.
ssd = [head('experiment'), '<ssd:System name="experiment">', ...
  '<ssd:Connectors><ssd:Connector name="w_ref" kind="input"><ssc:Int32/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', FEED, '</ssd:Elements><ssd:Connections>', ...
  '<ssd:Connection startConnector="w_ref" endElement="F" endConnector="Float64_continuous_input"/>', ...
  '<ssd:Connection startElement="F" startConnector="Float64_continuous_output" endConnector="y"/>', ...
  '</ssd:Connections></ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0.5" stopTime="2"/>', newline, '</ssd:SystemStructureDescription>', newline];
filewrite([work, '/experiment.ssd'], ssd);
[p, report] = NFlow.ssp.import([work, '/experiment.ssd'], work);
assert_isfalse(any(strcmp({report.level}, 'error')));
m = jsondecode(fileread(p));
assert_isequal(m.startTime, 0.5);
assert_isequal(m.runtime, 2);
[blocks, ids, types] = auditBlocks(m);
inport = blocks{strcmp(ids, 'w_ref')};
assert_isequal(inport.type, 'Inport');
assert_isequal(inport.params.Port, 1);
assert_isequal(inport.params.name, 'w_ref');
assert_isequal(inport.params.DataType, 'int32');
assert_istrue(any(strcmp(auditLinks(m), 'w_ref->F')));
%=============================================================================
% P19: import then export keeps the experiment, the system name and the
% connector types, and records the generating tool and date.
[e2, report] = NFlow.ssp.export(p, [work, '/experiment_back.ssp'], 'SSPVersion', '2.0');
assert_isfalse(any(strcmp({report.level}, 'error')));
assert_istrue(NFlow.ssp.validate(e2));
s = NFlow.ssp.read(e2);
assert_isequal(s.ssd.name, 'experiment');
assert_isequal(s.ssd.system.name, 'experiment');
assert_isequal(s.ssd.defaultExperiment.startTime, 0.5);
assert_isequal(s.ssd.defaultExperiment.stopTime, 2);
attrs = s.ssd.attributes;
assert_isequal(attrs{strcmp(attrs(:, 1), 'generationTool'), 2}, 'Nelson NFlow');
assert_isfalse(isempty(attrs{strcmp(attrs(:, 1), 'generationDateAndTime'), 2}));
%=============================================================================
% P02: a linear transformation becomes Gain and Bias blocks.
% P06: km to m becomes a Unit Conversion block.
% P10: a connection to an unknown connector is reported.
ssd = [head('transforms'), '<ssd:System name="transforms">', OUTY, '<ssd:Elements>', ...
  '<ssd:Component name="D" type="application/x-fmu-sharedlibrary" source="Dahlquist.fmu">', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Float64 unit="km"/></ssd:Connector></ssd:Connectors></ssd:Component>', ...
  strrep(strrep(FEED, '"F"', '"G"'), '<ssc:Float64/></ssd:Connector><ssd:Connector name="Float64_continuous_output"', ...
  '<ssc:Float64 unit="m"/></ssd:Connector><ssd:Connector name="Float64_continuous_output"'), ...
  strrep(FEED, '"F"', '"L"'), ...
  '</ssd:Elements><ssd:Connections>', ...
  '<ssd:Connection startElement="D" startConnector="x" endElement="L" endConnector="Float64_continuous_input">', ...
  '<ssc:LinearTransformation factor="3" offset="1"/></ssd:Connection>', ...
  '<ssd:Connection startElement="D" startConnector="x" endElement="G" endConnector="Float64_continuous_input"/>', ...
  '<ssd:Connection startElement="L" startConnector="nope" endConnector="y"/>', ...
  '</ssd:Connections></ssd:System>', newline, ...
  '<ssd:Units><ssc:Unit name="m"><ssc:BaseUnit m="1"/></ssc:Unit>', ...
  '<ssc:Unit name="km"><ssc:BaseUnit m="1" factor="1000"/></ssc:Unit></ssd:Units>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, '</ssd:SystemStructureDescription>', newline];
filewrite([work, '/transforms.ssd'], ssd);
[p, report] = NFlow.ssp.import([work, '/transforms.ssd'], work);
assert_istrue(any(strcmp({report.code}, 'linearTransformation')));
assert_istrue(any(strcmp({report.code}, 'unitConversion')));
assert_istrue(any(strcmp({report.code}, 'invalidConnection')));
assert_istrue(any(strcmp({report.code}, 'undrivenOutput')));
m = jsondecode(fileread(p));
[blocks, ids, types] = auditBlocks(m);
g = blocks{strcmp(types, 'Gain')};
assert_isequal(g.params.Gain, 3);
b = blocks{strcmp(types, 'Bias')};
assert_isequal(b.params.Bias, 1);
u = blocks{strcmp(types, 'UnitConversion')};
assert_isequal({u.params.InputUnit, u.params.OutputUnit}, {'km', 'm'});
%=============================================================================
% P04: a nested system becomes a subsystem, and its output reaches the root.
% P05, P05b: the prefix of a system parameter binding selects the component.
% P07: a Model Exchange component becomes a Model Exchange FMU block.
% P12: element names that sanitize to the same identifier stay distinct.
binding = ['<ssd:ParameterBindings><ssd:ParameterBinding prefix="Source."><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="2.0" name="p"><ssv:Parameters>', ...
  '<ssv:Parameter name="k"><ssv:Float64 value="3"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>'];
ssd = [head('nested'), '<ssd:System name="nested">', OUTY, '<ssd:Elements>', ...
  '<ssd:System name="Inner">', '<ssd:Connectors><ssd:Connector name="xo" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', DAHL('D', ''), '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startElement="D" startConnector="x" endConnector="xo"/></ssd:Connections></ssd:System>', ...
  DAHL('Source', ''), '</ssd:Component>', DAHL('Gain', ''), '</ssd:Component>', ...
  DAHL('Gain-1', ' implementation="ModelExchange"'), '</ssd:Component>', DAHL('Gain_1', ''), '</ssd:Component>', ...
  '</ssd:Elements><ssd:Connections>', ...
  '<ssd:Connection startElement="Inner" startConnector="xo" endConnector="y"/>', ...
  '</ssd:Connections>', binding, '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, '</ssd:SystemStructureDescription>', newline];
filewrite([work, '/nested.ssd'], ssd);
[p, report] = NFlow.ssp.import([work, '/nested.ssd'], work);
assert_isfalse(any(strcmp({report.level}, 'error')));
m = jsondecode(fileread(p));
[blocks, ids, types] = auditBlocks(m);
assert_isequal(numel(unique(ids)), numel(ids));
inner = blocks{strcmp(ids, 'Inner')};
assert_isequal(inner.type, 'SubSystem');
src = blocks{strcmp(ids, 'Source')};
assert_isequal(src.params.parameterValues.k, 3);
gain = blocks{strcmp(ids, 'Gain')};
assert_istrue(~isfield(gain.params, 'parameterValues') || ~isfield(gain.params.parameterValues, 'k'));
fmuTypes = types(strcmp(types, 'fmu') | strcmp(types, 'fmuMe'));
assert_isequal(numel(fmuTypes), 4);
assert_isequal(nnz(strcmp(types, 'fmuMe')), 1);
assert_istrue(any(strcmp(auditLinks(m), 'Inner->y')));
out = sim(p);
% Dahlquist with k = 1 and forward Euler (h = 0.1) inside the subsystem.
assert_istrue(abs(out.y(end) - 0.9 ^ 10) < 1e-9);
%=============================================================================
% P14: a component that is another description becomes a subsystem.
% P16: Float64 values of an .ssv file are applied to the FMU block.
% P18: a parameter connector of the root system becomes a model parameter.
filewrite([work, '/k.ssv'], ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssv:ParameterSet version="2.0" name="k" xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues">', ...
  '<ssv:Parameters><ssv:Parameter name="k"><ssv:Float64 value="4"/></ssv:Parameter>', ...
  '<ssv:Parameter name="label"><ssv:String value="decay"/></ssv:Parameter></ssv:Parameters></ssv:ParameterSet>', newline]);
ssd = [head('composite'), '<ssd:System name="composite">', ...
  '<ssd:Connectors><ssd:Connector name="gainValue" kind="parameter"><ssc:Float64/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors><ssd:Elements>', ...
  '<ssd:Component name="Sub" type="application/x-ssp-definition" source="nested.ssd">', OUTY, '</ssd:Component>', ...
  DAHL('K', ''), '<ssd:ParameterBindings><ssd:ParameterBinding source="k.ssv"/></ssd:ParameterBindings></ssd:Component>', ...
  '</ssd:Elements><ssd:Connections>', ...
  '<ssd:Connection startElement="Sub" startConnector="y" endConnector="y"/>', ...
  '</ssd:Connections>', strrep(strrep(strrep(binding, ' prefix="Source."', ''), '"k"', '"gainValue"'), '"3"', '"2.5"'), ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, '</ssd:SystemStructureDescription>', newline];
filewrite([work, '/composite.ssd'], ssd);
[p, report] = NFlow.ssp.import([work, '/composite.ssd'], work);
assert_isfalse(any(strcmp({report.level}, 'error')));
m = jsondecode(fileread(p));
[blocks, ids, types] = auditBlocks(m);
assert_isequal(blocks{strcmp(ids, 'Sub')}.type, 'SubSystem');
assert_isequal(blocks{strcmp(ids, 'K')}.params.parameterValues.k, 4);
values = NFlow.ssp.readSsv([work, '/k.ssv']);
assert_isequal(values.label, 'decay');
prm = m.parameters;
if iscell(prm)
  prm = prm{1};
end
assert_isequal(prm(1).name, 'gainValue');
assert_isequal(prm(1).value, 2.5);
assert_isequal(prm(1).dataType, 'double');
%=============================================================================
rmdir(work, 's');
%=============================================================================
function [blocks, ids, types] = auditBlocks(m)
  blocks = m.blocks;
  if ~iscell(blocks)
    blocks = num2cell(blocks);
  end
  ids = cellfun(@(b) b.id, blocks, 'UniformOutput', false);
  types = cellfun(@(b) b.type, blocks, 'UniformOutput', false);
end
%=============================================================================
function links = auditLinks(m)
  c = m.connections;
  if ~iscell(c)
    c = num2cell(c);
  end
  links = cellfun(@(x) [x.from, '->', x.to], c, 'UniformOutput', false);
end
%=============================================================================
