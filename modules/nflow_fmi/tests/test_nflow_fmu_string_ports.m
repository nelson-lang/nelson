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
% FMU String ports. The test FMU (FMI 2.0 Co-Simulation, built from source)
% has a String input u, a String output y = "[" u "]" and a Real output n,
% the length of u. String variables become string ports of the fmu block.
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_fmu_string'];
mkdir(work);
fixture = [modulepath('nflow_fmi', 'root'), '/tests/fixtures/strfmu'];
srcFmu = [work, '/strfmu_src.fmu'];
zip(srcFmu, {'modelDescription.xml', 'sources'}, fixture);
stage = [work, '/stage'];
mkdir([stage, '/resources']);
fmu = [stage, '/resources/strfmu.fmu'];
NFlow.fmi.build(srcFmu, fmu);
%=============================================================================
% NFlow.fmi.toBlock declares the String output as a string port.
blk = NFlow.fmi.toBlock(fmu);
assert_isequal(blk.defaultParams.inputNames, {'u'});
assert_isequal(blk.defaultParams.outputNames, {'y', 'n'});
assert_isequal(blk.defaultParams.outputDataTypes, {'string', 'double'});
%=============================================================================
% A string signal drives the String input; the String output is a string
% signal, consistent from the first sample (coordinated initialization).
d = struct();
d.blocks = {...
  struct('id', 'c', 'type', 'stringConstant', 'inputs', 0, 'outputs', 1, ...
    'params', struct('String', 'hello')), ...
  struct('id', 'f', 'type', 'fmu', 'inputs', 1, 'outputs', 2, 'params', ...
    struct('path', fmu, 'outputDataTypes', {{'string', 'double'}})), ...
  struct('id', 'd', 'type', 'Display', 'inputs', 1, 'outputs', 0, 'params', struct()), ...
  struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nflow_fmu_str_y', 'SaveFormat', 'Array')), ...
  struct('id', 'tn', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
    'params', struct('VariableName', 'nflow_fmu_str_n', 'SaveFormat', 'Array'))};
d.connections = {struct('from', 'c', 'to', 'f', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'f', 'to', 'd', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'f', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0), ...
  struct('from', 'f', 'to', 'tn', 'fromIndex', 1, 'toIndex', 0)};
d.sampleTime = 0.1; d.duration = 0.3; d.solver = 'discrete'; d.variables = struct();
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
assert_isequal(r.status, 'done');
assert_isequal(r.signalTypes.f, {'string'; 'double'});
y = evalin('base', 'nflow_fmu_str_y');
n = evalin('base', 'nflow_fmu_str_n');
evalin('base', 'clear(''nflow_fmu_str_y'', ''nflow_fmu_str_n'')');
assert_istrue(isstring(y));
assert_istrue(all(y == "[hello]"));
assert_isequal(n(:), 5 * ones(numel(n), 1));
%=============================================================================
% A text output needs 'string' in outputDataTypes.
d2 = d;
d2.blocks{2}.params = struct('path', fmu);
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d2)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'outputDataTypes'));
evalin('base', 'clear(''nflow_fmu_str_y'', ''nflow_fmu_str_n'')');
% A text input needs a string signal.
d3 = d;
d3.blocks{1} = struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, ...
  'params', struct('Value', 1));
r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d3)));
assert_isequal(r.status, 'error');
assert_istrue(contains(r.reason, 'string signal'));
evalin('base', 'clear(''nflow_fmu_str_y'', ''nflow_fmu_str_n'')');
%=============================================================================
% SSP: String connectors are imported as string signals; the system output
% y logs a string array.
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="strsys" ', NS, '>', newline, ...
  '<ssd:System name="strsys">', ...
  '<ssd:Connectors><ssd:Connector name="y" kind="output"><ssc:String/></ssd:Connector>', ...
  '<ssd:Connector name="n" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="S" source="resources/strfmu.fmu" type="application/x-fmu-sharedlibrary">', ...
  '<ssd:Connectors><ssd:Connector name="u" kind="input"><ssc:String/></ssd:Connector>', ...
  '<ssd:Connector name="y" kind="output"><ssc:String/></ssd:Connector>', ...
  '<ssd:Connector name="n" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections>', ...
  '<ssd:Connection startElement="S" startConnector="y" endConnector="y"/>', ...
  '<ssd:Connection startElement="S" startConnector="n" endConnector="n"/>', ...
  '</ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="0.3"/>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
sspFile = [work, '/strsys.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources']}, [stage, '/']);
[p, report] = NFlow.ssp.import(sspFile, work);
assert_istrue(~any(strcmp({report.level}, 'error')));
out = sim(p);
ylog = out.logsout(find(strcmp({out.logsout.name}, 'y'), 1));
assert_istrue(isstring(ylog.values));
% The unconnected String input is empty: y = "[]".
assert_istrue(all(ylog.values == "[]"));
nlog = out.logsout(find(strcmp({out.logsout.name}, 'n'), 1));
assert_isequal(nlog.values(:), zeros(numel(nlog.values), 1));
% Export keeps the String connectors; the reimported model runs the same.
sspOut = [work, '/strsys_out.ssp'];
NFlow.ssp.export(p, sspOut);
unzip(sspOut, [work, '/out']);
text = fileread([work, '/out/SystemStructure.ssd']);
assert_istrue(~isempty(regexp(text, '<ssd:Connector name="y" kind="output">\s*<ssc:String/>', 'once')));
[p2, report2] = NFlow.ssp.import(sspOut, work, 'Name', 'strsys_again');
assert_istrue(~any(strcmp({report2.level}, 'error')));
out2 = sim(p2);
ylog = out2.logsout(find(strcmp({out2.logsout.name}, 'y'), 1));
assert_istrue(all(ylog.values == "[]"));
%=============================================================================
rmdir(work, 's');
%=============================================================================
