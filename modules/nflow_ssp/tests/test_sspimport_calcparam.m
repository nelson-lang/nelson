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
% Calculated parameters: a parameter connection from the calculatedParameter
% of one component to the parameter of another sets the target when the
% model initializes. The test FMU computes k2 = 3 k and outputs y = g.
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_sspimport_calcparam'];
fixture = [modulepath('nflow_ssp', 'root'), '/tests/fixtures/calcparam'];
stage = [work, '/stage'];
mkdir([stage, '/resources']);
srcFmu = [work, '/calc_src.fmu'];
zip(srcFmu, {'modelDescription.xml', 'sources'}, fixture);
fmu = [stage, '/resources/calc.fmu'];
NFlow.fmi.build(srcFmu, fmu);
%=============================================================================
% Engine: B.g follows A.k2, computed from A's parameter k = 5.
d = struct();
d.blocks = {...
  struct('id', 'A', 'type', 'fmu', 'inputs', 0, 'outputs', 1, 'params', ...
    struct('path', fmu, 'outputNames', {{'y'}}, 'parameterValues', struct('k', 5))), ...
  struct('id', 'B', 'type', 'fmu', 'inputs', 0, 'outputs', 1, 'params', ...
    struct('path', fmu, 'outputNames', {{'y'}}, 'parameterSources', ...
    {{struct('parameter', 'g', 'block', 'A', 'variable', 'k2')}})), ...
  struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'calc_y', 'SaveFormat', 'Array', ...
    'Decimation', 1, 'MaxDataPoints', 'inf'))};
d.connections = {struct('from', 'B', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
d.sampleTime = 0.1; d.duration = 0.3; d.solver = 'discrete'; d.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
y = evalin('base', 'calc_y');
evalin('base', 'clear(''calc_y'')');
assert_isapprox(y(:), 15 * ones(numel(y), 1), 1e-12);
% A link to a block that is not an FMU stops the run with a diagnostic.
d.blocks{2}.params.parameterSources = {struct('parameter', 'g', 'block', 'tw', 'variable', 'k2')};
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'error');
evalin('base', 'clear(''calc_y'')');
%=============================================================================
% SSP: A.k2 -> B.g, B.y -> system output y; A's k bound to 5.
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="calc" ', NS, '>', newline, ...
  '<ssd:System name="calc">', ...
  '<ssd:Connectors><ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="A" source="resources/calc.fmu" type="application/x-fmu-sharedlibrary">', ...
  '<ssd:Connectors><ssd:Connector name="k2" kind="calculatedParameter"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:ParameterBindings><ssd:ParameterBinding><ssd:ParameterValues>', ...
  '<ssv:ParameterSet version="1.0" name="pa"><ssv:Parameters>', ...
  '<ssv:Parameter name="k"><ssv:Real value="5"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet></ssd:ParameterValues></ssd:ParameterBinding></ssd:ParameterBindings>', ...
  '</ssd:Component>', ...
  '<ssd:Component name="B" source="resources/calc.fmu" type="application/x-fmu-sharedlibrary">', ...
  '<ssd:Connectors><ssd:Connector name="g" kind="parameter"><ssc:Real/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections>', ...
  '<ssd:Connection startElement="A" startConnector="k2" endElement="B" endConnector="g"/>', ...
  '<ssd:Connection startElement="B" startConnector="y" endConnector="y"/>', ...
  '</ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="0.3"/>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
sspFile = [work, '/calc.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources']}, [stage, '/']);
[p, report] = NFlow.ssp.import(sspFile, work);
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(any(strcmp({report.code}, 'parameterLink')));
out = sim(p);
ylog = out.logsout(find(strcmp({out.logsout.name}, 'y'), 1));
assert_isapprox(ylog.values(:), 15 * ones(numel(ylog.values), 1), 1e-12);
%=============================================================================
% Export: the link is written back as a parameter connection, and the
% source connector keeps its calculatedParameter kind.
sspOut = [work, '/calc_out.ssp'];
NFlow.ssp.export(p, sspOut);
names = unzip(sspOut, [work, '/out']);
text = fileread([work, '/out/SystemStructure.ssd']);
assert_istrue(contains(text, '<ssd:Connection startElement="A" startConnector="k2" endElement="B" endConnector="g"/>'));
assert_istrue(contains(text, '<ssd:Connector name="k2" kind="calculatedParameter">'));
[p2, report2] = NFlow.ssp.import(sspOut, work, 'Name', 'calc_again');
assert_istrue(~any(strcmp({report2.level}, 'error')));
out2 = sim(p2);
ylog = out2.logsout(find(strcmp({out2.logsout.name}, 'y'), 1));
assert_isapprox(ylog.values(:), 15 * ones(numel(ylog.values), 1), 1e-12);
%=============================================================================
rmdir(work, 's');
%=============================================================================
