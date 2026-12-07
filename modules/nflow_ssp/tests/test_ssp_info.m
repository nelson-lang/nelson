%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ENGLISH IMPOSED-->
%=============================================================================
% NFlow.ssp.info reads the SystemStructure.ssd of an SSP (System Structure and
% Parameterization) archive and reports the system name, its components (each
% referencing an FMU) and the connections between them.
%=============================================================================
ssd = [...
  '<?xml version="1.0" encoding="UTF-8"?>', char(10), ...
  '<ssd:SystemStructureDescription version="1.0" name="mini"', ...
  ' xmlns:ssd="http://ssp-standard.org/SSP1/SystemStructureDescription"', ...
  ' xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon">', char(10), ...
  '  <ssd:System name="mini">', char(10), ...
  '    <ssd:Elements>', char(10), ...
  '      <ssd:Component name="A" source="resources/a.fmu" type="application/x-fmu-sharedlibrary" implementation="CoSimulation"/>', char(10), ...
  '      <ssd:Component name="B" source="resources/b.fmu" type="application/x-fmu-sharedlibrary" implementation="CoSimulation"/>', char(10), ...
  '    </ssd:Elements>', char(10), ...
  '    <ssd:Connections>', char(10), ...
  '      <ssd:Connection startElement="A" startConnector="y" endElement="B" endConnector="u"/>', char(10), ...
  '    </ssd:Connections>', char(10), ...
  '  </ssd:System>', char(10), ...
  '</ssd:SystemStructureDescription>', char(10)];

staging = tempname();
mkdir(staging);
fid = fopen([staging, filesep, 'SystemStructure.ssd'], 'wt');
fwrite(fid, ssd);
fclose(fid);
sspFile = [tempname(), '.ssp'];
zip(sspFile, fullfile(staging, 'SystemStructure.ssd'), [staging, filesep]);

info = NFlow.ssp.info(sspFile);
asserts.isequal(info.name, 'mini');
asserts.isequal(numel(info.components), 2);
asserts.isequal(info.components(1).name, 'A');
asserts.isequal(info.components(1).source, 'resources/a.fmu');
asserts.isequal(info.components(1).implementation, 'CoSimulation');
asserts.isequal(info.components(2).name, 'B');
asserts.isequal(numel(info.connections), 1);
asserts.isequal(info.connections(1).startElement, 'A');
asserts.isequal(info.connections(1).startConnector, 'y');
asserts.isequal(info.connections(1).endElement, 'B');
asserts.isequal(info.connections(1).endConnector, 'u');

% Standard-level fields: version, variants, validity, SSP 1.0 exportability.
asserts.isequal(info.version, '1.0');
asserts.isequal(info.variant, 'SystemStructure.ssd');
asserts.isequal(info.variants, {'SystemStructure.ssd'});
asserts.istrue(islogical(info.valid));
asserts.istrue(isstruct(info.validation));
asserts.istrue(info.exportableTo10);
asserts.istrue(isempty(info.exportIssues));
asserts.istrue(isstruct(info.diagnostics));
[valid, report] = NFlow.ssp.validate(sspFile);
asserts.isequal(valid, info.valid);
asserts.isequal(numel(report), numel(info.validation));

% SSP 2.0 content that SSP 1.0 cannot represent.
staging2 = tempname();
mkdir(staging2);
copyfile([modulepath('nflow_ssp'), '/tests/data/v2_lossy.ssd'], [staging2, filesep, 'SystemStructure.ssd']);
sspFile2 = [tempname(), '.ssp'];
zip(sspFile2, fullfile(staging2, 'SystemStructure.ssd'), [staging2, filesep]);
info2 = NFlow.ssp.info(sspFile2);
asserts.isequal(info2.version, '2.0');
asserts.istrue(info2.valid);
asserts.isfalse(info2.exportableTo10);
asserts.istrue(numel(info2.exportIssues) > 0);
rmdir(staging2, 's');
rmfile(sspFile2);

% A missing file is an error.
asserts.checkerror('NFlow.ssp.info([tempdir(), ''no_such.ssp''])', [_('SSP file not found: '), tempdir(), ...
  'no_such.ssp']);
rmdir(staging, 's');
rmfile(sspFile);
%=============================================================================
