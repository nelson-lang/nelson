%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
ncc('--help');
work = tempname();
mkdir(work);
cleanup = onCleanup(@() rmdir(work, 's'));
project = nelson.compiler.internal.project('new');
project.Build.AppFile = fullfile(work, 'entry.m');
filewrite(project.Build.AppFile, 'function entry(varargin); end');
project.Build.TreatInputsAsNumeric = true;
project = nelson.compiler.internal.project('validate', project);
filename = fullfile(work, 'numeric.ncproj');
nelson.compiler.internal.project('save', project, filename);
asserts.isequal(nelson.compiler.internal.project('load', filename), project);
asserts.istrue(nelson.compiler.internal.project('options', project).TreatInputsAsNumeric);
asserts.istrue(contains(nelson.compiler.internal.project('command', project), 'options.TreatInputsAsNumeric = true;'));
for invalid = {[], 2, NaN, 'enabled', [true false]}
  current = project;
  current.Build.TreatInputsAsNumeric = invalid{1};
  rejected(@() nelson.compiler.internal.project('validate', current));
end
current = project;
current.Build = rmfield(current.Build, 'TreatInputsAsNumeric');
rejected(@() nelson.compiler.internal.project('validate', current));
current.Version = 4;
current.Build = rmfield(current.Build, 'SupportPackages');
current.LastBuild.ReportFile = strrep(fullfile(work, 'buildresult.json'), '\', '/');
current.LastBuild.ReportSHA256 = repmat('a', 1, 64);
current.LastBuild.SourcesSHA256 = repmat('b', 1, 64);
current.LastBuild.SettingsSHA256 = nelson.compiler.internal.projectResult('fingerprint', current);
migrated = nelson.compiler.internal.project('validate', current);
asserts.isequal(migrated.Version, 6);
asserts.isfalse(migrated.Build.TreatInputsAsNumeric);
asserts.isequal(migrated.LastBuild.ReportSHA256, current.LastBuild.ReportSHA256);
asserts.isequal(migrated.LastBuild.SourcesSHA256, current.LastBuild.SourcesSHA256);
asserts.isequal(migrated.LastBuild.SettingsSHA256, nelson.compiler.internal.projectResult('fingerprint', migrated));
filewrite(filename, jsonencode(current));
asserts.isequal(nelson.compiler.internal.project('load', filename), migrated);
current.Build.Verbose = true;
altered = nelson.compiler.internal.project('validate', current);
asserts.isequal(altered.LastBuild.SettingsSHA256, current.LastBuild.SettingsSHA256);
asserts.isfalse(strcmp(altered.LastBuild.SettingsSHA256, nelson.compiler.internal.projectResult('fingerprint', ...
  altered)));
filewrite(filename, jsonencode(current));
altered = nelson.compiler.internal.project('load', filename);
asserts.isfalse(strcmp(altered.LastBuild.SettingsSHA256, nelson.compiler.internal.projectResult('fingerprint', ...
  altered)));
clear cleanup;

function rejected(callback)
  failed = false;
  try; callback(); catch; failed = true; end
  asserts.istrue(failed);
end
