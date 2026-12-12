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
% NFlow.ssp.import compiles a component model that ships its C sources but no binary
% for this platform: the copy of the package next to the model is built, the
% package itself is left as it is, and the model runs.
%=============================================================================
fmiReady = false;
try
  fmiReady = nelson.nflow.internal.fmiAvailable();
catch
end
skip_testsuite(~fmiReady, 'nflow_fmi runtime not available');
work = [tempname(), '_sspimport_fmubuild'];
tree = [work, '/tree'];
mkdir(tree);
unzip([modulepath('nflow_fmi', 'root'), '/examples/Dahlquist.fmu'], tree);
rmdir([tree, '/binaries'], 's');
stage = [work, '/stage'];
mkdir([stage, '/resources']);
zip([stage, '/resources/Dahlquist.fmu'], {[tree, '/modelDescription.xml'], [tree, '/sources']}, [tree, '/']);
NS = ['xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription" ', ...
  'xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon"'];
ssd = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssd:SystemStructureDescription version="1.0" name="decay" ', NS, '>', newline, ...
  '<ssd:System name="decay">', ...
  '<ssd:Connectors><ssd:Connector name="x1" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '<ssd:Elements>', ...
  '<ssd:Component name="D1" source="resources/Dahlquist.fmu" type="application/x-fmu-sharedlibrary">', ...
  '<ssd:Connectors><ssd:Connector name="x" kind="output"><ssc:Real/></ssd:Connector></ssd:Connectors>', ...
  '</ssd:Component></ssd:Elements>', ...
  '<ssd:Connections><ssd:Connection startElement="D1" startConnector="x" endConnector="x1"/></ssd:Connections>', ...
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
assert_istrue(any(strcmp({report.code}, 'fmuBuilt')));
copyFmu = [work, '/decay_resources/resources/Dahlquist.fmu'];
names = unzip(copyFmu, [work, '/check1']);
assert_istrue(any(contains(names, 'binaries')));
% The package is unchanged.
names = unzip(sspFile, [work, '/check2']);
names = unzip([work, '/check2/resources/Dahlquist.fmu'], [work, '/check3']);
assert_istrue(~any(contains(names, 'binaries')));
%=============================================================================
% x(t) = 0.9^(t / 0.1) for the forward Euler steps of the FMU.
out = sim(p);
x1 = out.logsout(find(strcmp({out.logsout.name}, 'x1'), 1));
assert_istrue(abs(x1.values(end) - 0.9^10) < 1e-9);
% A second import under another name builds its own copy.
[~, report] = NFlow.ssp.import(sspFile, work, 'Name', 'decay_again');
assert_istrue(any(strcmp({report.code}, 'fmuBuilt')));
%=============================================================================
rmdir(work, 's');
%=============================================================================
