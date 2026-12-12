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
% NFlow.ssp.import with FMU components: a package built from the bundled Dahlquist
% FMU (dx/dt = -k x, x(0) = 1, output x, parameter k). D1 is parameterized by
% a system binding with a prefix; D2, inside a nested system, by an .ssv file
% whose names are mapped by an .ssm file, and is declared Model Exchange.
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
%=============================================================================
% Import.
[p, report] = NFlow.ssp.import(sspFile, work);
assert_istrue(~any(strcmp({report.level}, 'error')));
m = jsondecode(fileread(p));
d1 = [];
sub = [];
for i = 1:numel(m.blocks)
  b = NFlow.cellOrArrayElement(m.blocks, i);
  if strcmp(b.id, 'D1')
    d1 = b;
  elseif strcmp(b.id, 'Sub')
    sub = b;
  end
end
assert_isequal(d1.type, 'fmu');
assert_isequal(d1.params.outputNames, {'x'});
assert_isequal(d1.params.parameterValues.k, 3);
assert_istrue(isfile(d1.params.path));
assert_istrue(startsWith(strrep(d1.params.path, '\', '/'), strrep(fullfile(work, 'decay_resources'), '\', '/')));
assert_isequal(sub.type, 'SubSystem');
inner = sub.params.subsystem;
d2 = [];
for i = 1:numel(inner.blocks)
  b = NFlow.cellOrArrayElement(inner.blocks, i);
  if strcmp(b.id, 'D2')
    d2 = b;
  end
end
assert_isequal(d2.type, 'fmuMe');
assert_isequal(d2.params.parameterValues.k, 0.5);
% A Model Exchange component is integrated by the model's solver.
assert_isequal(m.solver, 'ode45');
%=============================================================================
% Simulation: x1 = exp(-3 t) decays faster than x2 = exp(-t / 2).
out = sim(p);
names = {out.logsout.name};
x1 = out.logsout(find(strcmp(names, 'x1'), 1)).values;
x2 = out.logsout(find(strcmp(names, 'x2'), 1)).values;
assert_istrue(x1(end) > 0 && x1(end) < 0.1);
assert_istrue(abs(x2(end) - exp(-0.5)) < 1e-3);
%=============================================================================
% A component that does not choose its interface follows the option.
p2 = NFlow.ssp.import(sspFile, work, 'Implementation', 'ModelExchange', 'Name', 'decay_me');
m2 = jsondecode(fileread(p2));
for i = 1:numel(m2.blocks)
  b = NFlow.cellOrArrayElement(m2.blocks, i);
  if strcmp(b.id, 'D1')
    assert_isequal(b.type, 'fmuMe');
    assert_isequal(b.params.parameterValues.k, 3);
  end
end
%=============================================================================
% A missing component model is an error of the report; strict mode refuses it.
delete([stage, '/resources/Dahlquist.fmu']);
ssdOnly = [stage, '/SystemStructure.ssd'];
[~, report] = NFlow.ssp.import(ssdOnly, work, 'Name', 'decay_missing');
missing = report(strcmp({report.code}, 'missingSource'));
assert_isequal(numel(missing), 2);
assert_isequal(missing(1).where, 'decay.D1');
try
  NFlow.ssp.import(ssdOnly, work, 'Name', 'decay_missing_strict', 'Strict', true);
  error('NFlow.ssp.import:test', 'strict mode accepted a missing component');
catch e
  assert_isequal(e.identifier, 'Nelson:nflow_ssp:importNotExact');
end
%=============================================================================
rmdir(work, 's');
%=============================================================================
