%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [output, sourceStatus] = project(action, varargin)
  output = [];
  sourceStatus = [];
  switch action
    case 'new'
      output = new_project();
    case 'validate'
      output = validate_project(varargin{1});
    case 'load'
      filename = project_filename(varargin{1});
      info = dir(filename);
      if numel(info) ~= 1 || info.isdir || info.bytes > 1024 * 1024
        error('Nelson:compiler:project:fileTooLarge', 'Expected a project file no larger than 1 MiB.');
      end
      output = validate_project(jsondecode(fileread(filename)), fileparts(filename));
    case 'save'
      proj = validate_project(varargin{1});
      filename = project_filename(varargin{2});
      replace = numel(varargin) == 3 && isequal(varargin{3}, true);
      if isfolder(filename) || (isfile(filename) && ~replace)
        error('Nelson:compiler:project:fileExists', 'Project file already exists.');
      end
      folder = fileparts(filename);
      if ~isfolder(folder); error('Nelson:compiler:project:directoryNotFound', 'Project directory does not exist.'); end
      temporary = [tempname(folder), '.ncproj'];
      cleanup = onCleanup(@() remove_temporary(temporary));
      if ~isempty(proj.LastBuild.ReportFile) ...
        && ~strcmp(proj.LastBuild.SettingsSHA256, nelson.compiler.internal.projectResult('fingerprint', proj))
        proj.LastBuild = nelson.compiler.internal.projectResult('empty');
      end
      stored = projectPaths(proj, folder, true);
      if ~isempty(stored.LastBuild.ReportFile)
        stored.LastBuild.SettingsSHA256 = nelson.compiler.internal.projectResult('fingerprint', stored);
      end
      filewrite(temporary, jsonencode(stored));
      info = dir(temporary);
      if numel(info) ~= 1 || info.bytes > 1024 * 1024
        error('Nelson:compiler:project:fileTooLarge', 'Expected a project file no larger than 1 MiB.');
      end
      [status, message] = movefile(temporary, filename, 'f');
      if ~status; error('Nelson:compiler:project:saveFailed', '%s', message); end
      output = filename;
      clear cleanup;
    case 'options'
      output = build_options(validate_project(varargin{1}));
    case 'analyze'
      proj = validate_project(varargin{1});
      options = build_options(proj);
      native = nelson.compiler.BuildOptions(options.AppFile, rmfield(struct(options), 'AppFile'));
      native.RuntimeMode = 'installed';
      native.NoConsole = strcmp(proj.Target, 'standaloneWindowsApplication');
      output = nelson.compiler.analyze(native);
    case 'build'
      proj = validate_project(varargin{1});
      options = build_options(proj);
      if strcmp(proj.Target, 'standaloneWindowsApplication')
        output = compiler.build.standaloneWindowsApplication(options);
      else
        output = compiler.build.standaloneApplication(options);
      end
    case 'installer-options'
      proj = validate_project(varargin{1});
      output = installer_options(proj, varargin{2});
    case 'record-build'
      output = validate_project(varargin{1});
      output.LastBuild = nelson.compiler.internal.projectResult('record', output, varargin{2});
    case 'restore-build'
      output = nelson.compiler.internal.projectResult('restore', validate_project(varargin{1}));
    case 'source-status'
      output = nelson.compiler.internal.projectSources(validate_project(varargin{1}));
    case 'package'
      proj = validate_project(varargin{1});
      result = varargin{2};
      if ~isa(result, 'compiler.build.Results')
        result = nelson.compiler.internal.projectResult('restore', proj);
        if isempty(result); error('Nelson:compiler:project:noSavedBuild', 'The project has no saved build.'); end
        sourceStatus = result.Sources;
      else
        sourceStatus = nelson.compiler.internal.projectSources(proj);
      end
      if strcmp(sourceStatus.State, 'changed')
        error('Nelson:compiler:staleBuild', '%s', sourceStatus.Message);
      end
      options = installer_options(proj, result);
      if isa(result, 'compiler.build.Results')
        compiler.package.installer(result, 'Options', options);
      else
        nelson.compiler.internal.projectResult('package', result, options);
      end
      output = options.OutputDir;
    case 'command'
      output = projectCommand(validate_project(varargin{1}));
    otherwise
      error('Nelson:compiler:project:unknownOperation', 'Unknown project operation: %s.', action);
  end
end

function proj = new_project()
  build = struct('AppFile', '', 'AdditionalFiles', {{}}, 'AutoDetectDataFiles', true, ...
    'CustomHelpTextFile', '', 'EmbedArchive', true, 'ExecutableName', '', ...
    'ExecutableIcon', '', 'ExecutableVersion', '1.0.0.0', 'OutputDir', '', ...
    'RuntimeLogFile', '', 'SupportPackages', {{'autodetect'}}, 'TreatInputsAsNumeric', false, 'Verbose', false);
  installer = struct(compiler.package.InstallerOptions('ApplicationName', 'Application'));
  installer.ApplicationName = '';
  installer.OutputDir = '';
  installer.DefaultInstallationDir = '';
  installer.RuntimeDelivery = 'none';
  proj = struct('Format', 'nelson.compiler.project', 'Version', 6, ...
    'Target', 'standaloneApplication', 'Build', build, 'Installer', installer, ...
    'LastBuild', nelson.compiler.internal.projectResult('empty'));
end

function proj = validate_project(proj, folder)
  defaults = new_project();
  if isstruct(proj) && isscalar(proj) && isfield(proj, 'Version') ...
    && (isequal(proj.Version, 1) || isequal(proj.Version, 2))
    check_fields(proj, fieldnames(rmfield(defaults, 'LastBuild')));
    proj.LastBuild = defaults.LastBuild;
  end
  check_fields(proj, fieldnames(defaults));
  if isequal(proj.Version, 3)
    check_fields(proj.LastBuild, {'ReportFile'; 'ReportSHA256'; 'SettingsSHA256'});
    proj.LastBuild.SourcesSHA256 = '';
  end
  legacy = isequal(proj.Version, 1);
  if ~isequal(proj.Format, defaults.Format) ...
    || (~legacy && ~isequal(proj.Version, 2) && ~isequal(proj.Version, 3) ...
    && ~isequal(proj.Version, 4) && ~isequal(proj.Version, 5) && ~isequal(proj.Version, defaults.Version))
    error('Nelson:compiler:project:unsupportedFormat', 'Unsupported compiler project format or version.');
  end
  if ~ischar(proj.Target) || ~any(strcmp(proj.Target, ...
    {'standaloneApplication', 'standaloneWindowsApplication'}))
    error('Nelson:compiler:project:invalidTarget', 'Invalid standalone target.');
  end
  if strcmp(proj.Target, 'standaloneWindowsApplication') && ~ispc()
    error('Nelson:compiler:project:targetRequiresWindows', 'The selected project target requires Windows.');
  end
  previousInputs = proj.Version < 5;
  previousPackages = proj.Version < 6;
  buildDefaults = defaults.Build;
  if previousInputs; buildDefaults = rmfield(buildDefaults, 'TreatInputsAsNumeric'); end
  if previousPackages; buildDefaults = rmfield(buildDefaults, 'SupportPackages'); end
  check_fields(proj.Build, fieldnames(buildDefaults));
  check_fields(proj.Installer, fieldnames(defaults.Installer));
  proj.LastBuild = nelson.compiler.internal.projectResult('validate', proj.LastBuild);
  restoreSignature = (nargin > 1 || previousPackages) && ~isempty(proj.LastBuild.ReportFile) && strcmp(proj.LastBuild.SettingsSHA256, ...
    nelson.compiler.internal.projectResult('fingerprint', proj));
  if previousInputs
    proj.Build.TreatInputsAsNumeric = false;
  end
  if previousPackages
    proj.Build.SupportPackages = {'autodetect'};
    proj.Build = orderfields(proj.Build, defaults.Build);
  end
  if nargin > 1 && ~legacy
    proj = projectPaths(proj, folder, false);
  end
  proj.Version = defaults.Version;
  for section = {'Build', 'Installer'}
    name = section{1};
    values = proj.(name);
    names = fieldnames(values);
    for k = 1:numel(names)
      key = names{k};
      value = values.(key);
      if strcmp(key, 'AdditionalFiles') && isempty(value); value = {}; end
      draft = any(strcmp(key, {'AppFile', 'ExecutableName', 'ApplicationName', 'OutputDir', 'DefaultInstallationDir'}));
      if draft && ischar(value) && isempty(value)
        values.(key) = '';
      else
        values.(key) = project_option(name, key, value);
      end
    end
    proj.(name) = values;
  end
  if ~isempty(proj.LastBuild.ReportFile)
    names = nelson.compiler.internal.optionValue('AdditionalFiles', proj.LastBuild.ReportFile);
    proj.LastBuild.ReportFile = names{1};
  end
  if restoreSignature
    proj.LastBuild.SettingsSHA256 = nelson.compiler.internal.projectResult('fingerprint', proj);
  end
  if strcmp(proj.Installer.RuntimeDelivery, 'web')
    error('Nelson:compiler:project:webDeliveryUnavailable', 'Runtime web delivery is not available.');
  end
end

function value = project_option(section, key, value)
  sourcePath = any(strcmp(key, {'AppFile', 'CustomHelpTextFile', 'ExecutableIcon', ...
    'InstallerIcon', 'InstallerLogo', 'AddRemoveProgramsIcon'}));
  if isstring(value) && isscalar(value); value = char(value); end
  % Projects can reopen missing sources so the user can repair their paths.
  % Public option objects still require those files before analysis or build.
  if sourcePath && ischar(value) && isrow(value) && ~isempty(value) && ~isfile(value) && ~isfolder(value)
    paths = nelson.compiler.internal.optionValue('AdditionalFiles', value);
    value = paths{1};
    [~, ~, extension] = fileparts(value);
    if strcmp(key, 'AppFile') && ~strcmp(extension, '.m')
      error('Nelson:compiler:project:appFileNotSource', 'AppFile must name a .m source file.');
    end
    if ~any(strcmp(key, {'AppFile', 'CustomHelpTextFile'})) && ...
      (~ispc() || ~any(strcmpi(extension, {'.jpg', '.jpeg', '.png', '.bmp', '.gif'})))
      error('Nelson:compiler:project:invalidImagePath', 'Invalid project image path or platform.');
    end
  elseif strcmp(section, 'Build')
    value = nelson.compiler.internal.optionValue(key, value);
  else
    value = nelson.compiler.internal.installerOption(key, value);
  end
end

function check_fields(value, names)
  if ~isstruct(value) || ~isscalar(value) || ~isequal(sort(fieldnames(value)), sort(names))
    error('Nelson:compiler:project:invalidFields', 'Invalid compiler project fields.');
  end
end

function options = build_options(proj)
  values = rmfield(proj.Build, 'AppFile');
  for key = {'ExecutableName', 'OutputDir'}
    if isempty(values.(key{1})); values = rmfield(values, key{1}); end
  end
  options = compiler.build.StandaloneApplicationOptions(proj.Build.AppFile);
  names = fieldnames(values);
  for k = 1:numel(names); options.(names{k}) = values.(names{k}); end
end

function options = installer_options(proj, result)
  if isa(result, 'compiler.build.Results')
    options = compiler.package.InstallerOptions(result);
  else
    options = compiler.package.InstallerOptions('ApplicationName', result.Distribution.applicationName, ...
      'Shortcut', result.Files{1});
  end
  names = fieldnames(proj.Installer);
  for k = 1:numel(names)
    key = names{k};
    value = proj.Installer.(key);
    if isempty(value) && any(strcmp(key, {'ApplicationName', 'OutputDir', 'DefaultInstallationDir'})); continue; end
    options.(key) = value;
  end
end

function filename = project_filename(value)
  if isstring(value) && isscalar(value); value = char(value); end
  if ~ischar(value) || ~isrow(value) || any(value < char(32))
    error('Nelson:compiler:project:filenameExpected', 'Expected a project filename.');
  end
  values = nelson.compiler.internal.optionValue('AdditionalFiles', value);
  filename = values{1};
  [~, ~, extension] = fileparts(filename);
  if ~strcmpi(extension, '.ncproj')
    error('Nelson:compiler:project:extensionExpected', 'Compiler projects use the .ncproj extension.');
  end
end

function remove_temporary(filename)
  if isfile(filename); rmfile(filename); end
end
