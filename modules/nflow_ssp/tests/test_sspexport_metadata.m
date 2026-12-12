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
% The MetaData and Signature elements of an SSP 2.0 description and of its
% root system go through NFlow.ssp.import and NFlow.ssp.export: inline content is written
% back, and the files they refer to are packaged again.
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_sspexport_metadata'];
stage = [work, '/stage'];
mkdir([stage, '/resources']);
mkdir([stage, '/extra/srmd']);
copyfile([modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], [stage, '/resources/Dahlquist.fmu']);
fid = fopen([stage, '/extra/srmd/decay.srmd'], 'wt');
fwrite(fid, ['<?xml version="1.0" encoding="UTF-8"?>', newline, '<srmd/>', newline]);
fclose(fid);
fid = fopen([stage, '/extra/srmd/decay.sig'], 'wt');
fwrite(fid, 'signature-bytes');
fclose(fid);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="2.0" name="decay" ', NS, '>', newline, ...
  '<ssd:System name="decay">', ...
  '<ssd:Connectors><ssd:Connector name="x1" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '<ssc:MetaData kind="general" type="text/plain"><ssc:Content>system notes</ssc:Content></ssc:MetaData>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="D1" source="resources/Dahlquist.fmu" type="application/x-fmu-sharedlibrary">', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Float64/></ssd:Connector></ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startElement="D1" startConnector="x" endConnector="x1"/></ssd:Connections>', ...
  '</ssd:System>', newline, ...
  '<ssd:DefaultExperiment startTime="0" stopTime="1"/>', newline, ...
  '<ssc:MetaData kind="quality" type="application/x-srmd" source="extra/srmd/decay.srmd">', ...
  '<ssc:Signature role="authenticity" type="application/octet-stream" source="extra/srmd/decay.sig"/>', ...
  '</ssc:MetaData>', newline, ...
  '<ssc:Signature role="suitability" type="text/plain"><ssc:Content>approved</ssc:Content></ssc:Signature>', newline, ...
  '</ssd:SystemStructureDescription>', newline];
fid = fopen([stage, '/SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
sspFile = [work, '/decay.ssp'];
zip(sspFile, {[stage, '/SystemStructure.ssd'], [stage, '/resources'], [stage, '/extra']}, [stage, '/']);
assert_istrue(NFlow.ssp.validate(sspFile));
[p, report] = NFlow.ssp.import(sspFile, work);
assert_istrue(~any(strcmp({report.level}, 'error')));
m = jsondecode(fileread(p));
assert_istrue(isfield(m.metadata.ssp, 'metaData'));
assert_istrue(isfield(m.metadata.ssp, 'systemMetaData'));
%=============================================================================
% SSP 2.0: the elements and their files are written back.
[e2, report] = NFlow.ssp.export(p, [work, '/decay2.ssp'], 'SSPVersion', '2.0');
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(NFlow.ssp.validate(e2));
s = NFlow.ssp.read(e2);
assert_istrue(any(strcmp(s.resources, 'extra/srmd/decay.srmd')));
assert_istrue(any(strcmp(s.resources, 'extra/srmd/decay.sig')));
txt = fileread([s.directory, '/SystemStructure.ssd']);
assert_istrue(contains(txt, 'source="extra/srmd/decay.srmd"'));
assert_istrue(contains(txt, 'source="extra/srmd/decay.sig"'));
assert_istrue(contains(txt, 'approved'));
assert_istrue(contains(txt, 'system notes'));
% Document level after DefaultExperiment, system level inside the system.
assert_istrue(strfind(txt, 'DefaultExperiment') < strfind(txt, 'decay.srmd'));
assert_istrue(strfind(txt, 'system notes') < strfind(txt, '</ssd:System>'));
%=============================================================================
% SSP 1.0 (tolerant): the file is valid in the version written.
[e1, report] = NFlow.ssp.export(p, [work, '/decay1.ssp'], 'SSPVersion', '1.0', 'Tolerant', true);
assert_istrue(~any(strcmp({report.level}, 'error')));
assert_istrue(NFlow.ssp.validate(e1));
%=============================================================================
rmdir(work, 's');
%=============================================================================
