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
% Importer registry: an external module registers an importer for '.xyz'
% files in its startup and removes it in its finish; load_system then loads an
% .xyz file through the importer. SSP registers its own importers.
%=============================================================================
% SSP packages and descriptions are registered by the nflow_ssp module.
list = NFlow.importers();
assert_istrue(isstruct(list));
assert_istrue(all(isfield(list, {'extension', 'handler', 'description', 'module'})));
assert_istrue(any(strcmp({list.extension}, '.ssp')));
assert_istrue(any(strcmp({list.extension}, '.ssd')));
k = find(strcmp({list.extension}, '.ssp'));
assert_isequal(list(k).module, 'nflow_ssp');
assert_isequal(list(k).handler, 'NFlow.ssp.internal.importer');
%=============================================================================
% A throwaway external module that registers an importer of '.xyz' files.
root = fullfile(tempdir(), 'nflow_xyz_importer_module');
if isdir(root)
  rmdir(root, 's');
end
mkdir(fullfile(root, 'etc'));
mkdir(fullfile(root, 'functions'));
fid = fopen(fullfile(root, 'module.json'), 'wt');
fprintf(fid, '%s
', jsonencode(struct('module', 'nflow_xyz_importer', 'title', 'nflow_xyz_importer', ...
  'version', '1.0.0', 'summary', 'Test importer of .xyz files.', 'description', 'Test importer of .xyz files.', ...
  'license', 'LGPL-3.0-or-later', 'builtin', false, 'platforms', {{'all'}}, 'nelson', '>=2.0.0', ...
  'dependencies', struct(), 'keywords', {{'nelson'}})));
fclose(fid);
fid = fopen(fullfile(root, 'etc', 'startup.m'), 'wt');
fprintf(fid, 'addpath(fullfile(modulepath(''nflow_xyz_importer''), ''functions''), ''-frozen'');\n');
fprintf(fid, 'NFlow.registerImporter(''XYZ'', @xyz_import, ''Description'', ''XYZ test model'', ''Module'', ''nflow_xyz_importer'');\n');
fclose(fid);
fid = fopen(fullfile(root, 'etc', 'finish.m'), 'wt');
fprintf(fid, 'NFlow.unregisterImporter(''.xyz'');\n');
fprintf(fid, 'rmpath(fullfile(modulepath(''nflow_xyz_importer''), ''functions''));\n');
fclose(fid);
% The importer reads a gain from the file and writes a model holding a
% constant block with that value.
fid = fopen(fullfile(root, 'functions', 'xyz_import.m'), 'wt');
fprintf(fid, 'function [nflowFile, report] = xyz_import(srcFile, options)\n');
fprintf(fid, '  [~, stem] = fileparts(srcFile);\n');
fprintf(fid, '  value = str2double(strtrim(fileread(srcFile)));\n');
fprintf(fid, '  model = struct(''version'', ''1.0.0'', ''format'', ''nflow-3'', ''name'', stem);\n');
fprintf(fid, '  model.blocks = {struct(''id'', ''c'', ''type'', ''Constant'', ''x'', 40, ''y'', 40, ''rotation'', 0, ''params'', struct(''Value'', value))};\n');
fprintf(fid, '  model.connections = {};\n');
fprintf(fid, '  nflowFile = fullfile(options.Destination, [stem, ''.nflow'']);\n');
fprintf(fid, '  fid = fopen(nflowFile, ''wt''); fprintf(fid, ''%%s'', jsonencode(model)); fclose(fid);\n');
fprintf(fid, '  report = struct(''source'', srcFile, ''value'', value);\n');
fprintf(fid, 'end\n');
fclose(fid);
addmodule(root, 'nflow_xyz_importer');
%=============================================================================
list = NFlow.importers();
k = find(strcmp({list.extension}, '.xyz'));
assert_isequal(numel(k), 1);
assert_isequal(list(k).handler, 'xyz_import');
assert_isequal(list(k).description, 'XYZ test model');
assert_isequal(list(k).module, 'nflow_xyz_importer');
%=============================================================================
% load_system goes through the importer (the extension is matched without
% regard to case).
srcFile = fullfile(tempdir(), 'xyz_importer_model.XYZ');
fid = fopen(srcFile, 'wt');
fprintf(fid, '2.5\n');
fclose(fid);
if bdIsLoaded('xyz_importer_model')
  close_system('xyz_importer_model', 0);
end
h = load_system(srcFile);
assert_istrue(isnumeric(h) && isscalar(h));
assert_isequal(getfullname(h), 'xyz_importer_model');
close_system('xyz_importer_model', 0);
% The internal entry point gives the importer's report and honours the
% destination folder.
dest = fullfile(tempdir(), 'xyz_importer_dest');
[nflowFile, report] = NFlow.internal.importModelFile(srcFile, dest);
assert_istrue(isfile(nflowFile));
assert_istrue(strncmp(strrep(nflowFile, '\', '/'), strrep(dest, '\', '/'), numel(dest)));
assert_isequal(report.value, 2.5);
%=============================================================================
% The finish of the module removes its importer.
removemodule('nflow_xyz_importer');
list = NFlow.importers();
assert_istrue(~any(strcmp({list.extension}, '.xyz')));
assert_checkerror('NFlow.internal.importModelFile(srcFile)', ...
  'No importer is registered for ''.xyz'' files (see NFlow.registerImporter).');
% Without an importer the .xyz file is read as a model file, and refused.
msg = '';
try
  load_system(srcFile);
catch e
  msg = e.message;
end
assert_istrue(~isempty(strfind(msg, 'is not an NFlow model')));
%=============================================================================
% Registration with a function name, replacement and removal.
assert_isequal(NFlow.registerImporter('.abc', 'xyz_import'), '.abc');
NFlow.registerImporter('abc', 'other_import', 'Description', 'replaced');
list = NFlow.importers();
k = find(strcmp({list.extension}, '.abc'));
assert_isequal(numel(k), 1);
assert_isequal(list(k).handler, 'other_import');
assert_isequal(list(k).description, 'replaced');
assert_istrue(NFlow.unregisterImporter('.ABC'));
assert_istrue(~NFlow.unregisterImporter('.abc'));
%=============================================================================
% Invalid registrations.
assert_checkerror('NFlow.registerImporter(''.nflow'', ''f'')', ...
  '''.nflow'' files are NFlow models: they need no importer.');
assert_checkerror('NFlow.registerImporter(''.a b'', ''f'')', ...
  'Invalid file extension: ''.a b''. An extension is a dot followed by letters, digits, ''_'' or ''-''.');
assert_checkerror('NFlow.registerImporter(''.abc'', @(f, o) f)', ...
  'The importer must be a handle to a named function or its name.');
assert_checkerror('NFlow.registerImporter(''.abc'', ''f'', ''Color'', 1)', ...
  'Unknown option ''Color''. Options are ''Description'' and ''Module''.');
%=============================================================================
delete(srcFile);
rmdir(root, 's');
%=============================================================================
