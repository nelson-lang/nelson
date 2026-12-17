%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [fmuPath, built] = build(fmuFile, varargin)
  % Compile the C sources of an FMU into a binary for this platform.
  %   fmuPath = NFlow.fmi.build(fmuFile)
  %   fmuPath = NFlow.fmi.build(fmuFile, outFile)
  %   [fmuPath, built] = NFlow.fmi.build(..., 'OnlyIfMissing', true)
  %
  % The sources are those of sources/buildDescription.xml (FMI 3.0) or of the
  % SourceFiles of the model description (FMI 2.0). The binary is written to
  % binaries/<platform>/<modelIdentifier> in a copy of the FMU (outFile), or
  % in the FMU itself without outFile. With 'OnlyIfMissing', an FMU that has
  % a binary for this platform is left as it is (built is false).
  narginchk(1, 4);
  fmuFile = convertStringsToChars(fmuFile);
  if ~ischar(fmuFile) || ~isfile(fmuFile)
    error('Nelson:nflow_fmi:fmuNotFound', 'FMU not found: %s', char(fmuFile));
  end
  args = varargin;
  outFile = '';
  if mod(numel(args), 2) == 1
    outFile = convertStringsToChars(args{1});
    args(1) = [];
  end
  onlyIfMissing = false;
  for k = 1:2:numel(args)
    if ~strcmpi(convertStringsToChars(args{k}), 'OnlyIfMissing')
      error('Nelson:nflow_fmi:invalidOption', 'Unknown option ''%s''.', char(args{k}));
    end
    onlyIfMissing = logical(args{k + 1});
  end
  if isempty(outFile)
    outFile = fmuFile;
  end
  built = false;
  work = tempname();
  mkdir(work);
  cleanup = onCleanup(@() removeTree(work)); %#ok<NASGU>
  root = fullfile(work, 'fmu');
  mkdir(root);
  unzip(fmuFile, root);
  md = fullfile(root, 'modelDescription.xml');
  if ~isfile(md)
    error('Nelson:nflow_fmi:invalidFmu', 'The FMU has no modelDescription.xml.');
  end
  mdText = fileread(md);
  version = attributeOf(mdText, 'fmiModelDescription', 'fmiVersion');
  if startsWith(version, '3')
    configs = fmi3Configurations(root, mdText);
    headers = headerDirectory('fmi3');
    major = 3;
  elseif startsWith(version, '2')
    configs = fmi2Configurations(mdText);
    headers = headerDirectory('fmi2');
    major = 2;
  else
    error('Nelson:nflow_fmi:unsupportedFmiVersion', 'FMI version ''%s'' is not supported.', version);
  end
  [platform, ext] = binaryPlatform(major);
  binDir = fullfile(root, 'binaries', platform);
  if onlyIfMissing && hasBinaries(mdText, binDir, ext)
    if ~strcmp(samePath(fmuFile), samePath(outFile))
      copyfile(fmuFile, outFile);
    end
    fmuPath = outFile;
    return
  end
  % Only the configurations whose source files are all in the archive.
  keep = true(1, numel(configs));
  for k = 1:numel(configs)
    for i = 1:numel(configs(k).sources)
      keep(k) = keep(k) && isfile(fullfile(root, 'sources', strrep(configs(k).sources{i}, '/', filesep)));
    end
  end
  configs = configs(keep);
  if isempty(configs)
    error('Nelson:nflow_fmi:noSources', 'The FMU has no binary for this platform and ships no source files.');
  end
  [status, compiler] = havecompiler();
  if ~status || isempty(compiler)
    error('Nelson:nflow_fmi:noCompiler', 'No C compiler is configured: see configuremsvc or configuremingw.');
  end
  if ispc()
    try
      loadcompilerconf();
    catch
    end
  end
  if ~isfolder(binDir)
    mkdir(binDir);
  end
  for k = 1:numel(configs)
    lib = compileConfiguration(configs(k), root, headers, fullfile(work, sprintf('build%d', k)), ext);
    copyfile(lib, fullfile(binDir, [configs(k).modelIdentifier, ext]));
  end
  % The archive is written again with the new binary.
  entries = {};
  d = dir(root);
  for k = 1:numel(d)
    if ~any(strcmp(d(k).name, {'.', '..'}))
      entries{end + 1} = fullfile(root, d(k).name); %#ok<AGROW>
    end
  end
  staged = [work, '.fmu'];
  zip(staged, entries, [root, filesep]);
  outDir = fileparts(outFile);
  if ~isempty(outDir) && ~isfolder(outDir)
    mkdir(outDir);
  end
  copyfile(staged, outFile);
  delete(staged);
  fmuPath = outFile;
  built = true;
end
%=============================================================================
function tf = hasBinaries(mdText, binDir, ext)
  % True when every model identifier of the FMU has a binary in binDir.
  ids = {};
  for kind = {'CoSimulation', 'ModelExchange', 'ScheduledExecution'}
    id = attributeOf(mdText, kind{1}, 'modelIdentifier');
    if ~isempty(id) && ~any(strcmp(ids, id))
      ids{end + 1} = id; %#ok<AGROW>
    end
  end
  tf = ~isempty(ids) && isfolder(binDir);
  for k = 1:numel(ids)
    tf = tf && isfile(fullfile(binDir, [ids{k}, ext]));
  end
end
%=============================================================================
function p = samePath(p)
  p = lower(strrep(char(p), '\', '/'));
end
%=============================================================================
function configs = fmi3Configurations(root, mdText)
  % Build configurations of sources/buildDescription.xml.
  configs = struct('modelIdentifier', {}, 'sources', {}, 'definitions', {}, 'includes', {});
  file = fullfile(root, 'sources', 'buildDescription.xml');
  if ~isfile(file)
    return
  end
  txt = fileread(file);
  blocks = regexp(txt, '<BuildConfiguration\b[^>]*>.*?</BuildConfiguration>', 'match');
  for k = 1:numel(blocks)
    b = blocks{k};
    id = attributeOf(b, 'BuildConfiguration', 'modelIdentifier');
    if isempty(id)
      id = attributeOf(mdText, 'CoSimulation', 'modelIdentifier');
    end
    sources = regexp(b, '<SourceFile\b[^>]*\bname="([^"]*)"', 'tokens');
    defs = regexp(b, '<PreprocessorDefinition\b([^>]*)/?>', 'tokens');
    definitions = {};
    for i = 1:numel(defs)
      name = regexp(defs{i}{1}, '\bname="([^"]*)"', 'tokens', 'once');
      value = regexp(defs{i}{1}, '\bvalue="([^"]*)"', 'tokens', 'once');
      if isempty(name)
        continue
      end
      if isempty(value)
        definitions{end + 1} = name{1}; %#ok<AGROW>
      else
        definitions{end + 1} = [name{1}, '=', value{1}]; %#ok<AGROW>
      end
    end
    % A shared library exports the FMI functions without prefix.
    definitions{end + 1} = 'FMI3_OVERRIDE_FUNCTION_PREFIX'; %#ok<AGROW>
    includes = regexp(b, '<IncludeDirectory\b[^>]*\bname="([^"]*)"', 'tokens');
    configs(end + 1) = struct('modelIdentifier', id, 'sources', {cellfun(@(c) c{1}, sources, ...
      'UniformOutput', false)}, 'definitions', {definitions}, 'includes', {cellfun(@(c) c{1}, ...
      includes, 'UniformOutput', false)}); %#ok<AGROW>
  end
end
%=============================================================================
function configs = fmi2Configurations(mdText)
  % SourceFiles of the Co-Simulation and Model Exchange interfaces. FMI 2.0
  % has no standard switch for the function prefix of a shared library;
  % DISABLE_PREFIX is the one of the sources of common FMU generators.
  configs = struct('modelIdentifier', {}, 'sources', {}, 'definitions', {}, 'includes', {});
  for kind = {'CoSimulation', 'ModelExchange'}
    block = regexp(mdText, ['<', kind{1}, '\b[^>]*>.*?</', kind{1}, '>'], 'match', 'once');
    if isempty(block)
      continue
    end
    id = attributeOf(block, kind{1}, 'modelIdentifier');
    if isempty(id) || any(strcmp({configs.modelIdentifier}, id))
      continue
    end
    files = regexp(block, '<File\b[^>]*\bname="([^"]*)"', 'tokens');
    if isempty(files)
      continue
    end
    configs(end + 1) = struct('modelIdentifier', id, 'sources', {cellfun(@(c) c{1}, files, ...
      'UniformOutput', false)}, 'definitions', {{'DISABLE_PREFIX'}}, 'includes', {{}}); %#ok<AGROW>
  end
end
%=============================================================================
function built = compileConfiguration(cfg, root, headers, buildRoot, ext)
  % A shared library built by CMake from the sources of one configuration.
  mkdir(buildRoot);
  src = strrep(fullfile(root, 'sources'), '\', '/');
  files = cellfun(@(f) ['"', src, '/', f, '"'], cfg.sources, 'UniformOutput', false);
  includes = [{src, strrep(headers, '\', '/')}, cellfun(@(i) [src, '/', i], cfg.includes, ...
    'UniformOutput', false)];
  id = cfg.modelIdentifier;
  cml = {'cmake_minimum_required(VERSION 3.16)', 'cmake_policy(SET CMP0091 NEW)', ...
    ['project(', id, ' C)'], 'set(CMAKE_MSVC_RUNTIME_LIBRARY "MultiThreaded")', ...
    ['add_library(', id, ' SHARED ', strjoin(files, ' '), ')'], ...
    ['set_target_properties(', id, ' PROPERTIES PREFIX "" OUTPUT_NAME "', id, '")'], ...
    ['target_include_directories(', id, ' PRIVATE "', strjoin(includes, '" "'), '")']};
  if ~isempty(cfg.definitions)
    cml{end + 1} = ['target_compile_definitions(', id, ' PRIVATE ', strjoin(cfg.definitions, ' '), ')'];
  end
  fid = fopen(fullfile(buildRoot, 'CMakeLists.txt'), 'wt');
  fprintf(fid, '%s\n', cml{:});
  fclose(fid);
  out = fullfile(buildRoot, 'build');
  [ok, msg] = cmake('-S', ['"', buildRoot, '"'], '-B', ['"', out, '"']);
  if ok
    [ok, msg] = cmake('--build', ['"', out, '"'], '--config', 'Release');
  end
  if ~ok
    error('Nelson:nflow_fmi:buildFailed', 'The FMU sources cannot be compiled:\n%s', msg);
  end
  built = '';
  for c = {fullfile(out, 'Release', [id, ext]), fullfile(out, [id, ext])}
    if isfile(c{1})
      built = c{1};
      break
    end
  end
  if isempty(built)
    error('Nelson:nflow_fmi:buildFailed:libraryNotFound', 'The compiled library %s%s is not found.', id, ext);
  end
end
%=============================================================================
function [platform, ext] = binaryPlatform(major)
  % Binary folder of this platform: the FMI 3.0 platform tuple, or the FMI 2.0
  % name for x86 platforms (other FMI 2.0 platforms use the tuple, as in
  % FMI 2.0.4).
  ext = getdynlibext();
  arch = computer('arch');
  switch arch
    case 'woa64'
      tuple = 'aarch64-windows';
      legacy = '';
    case 'win64'
      tuple = 'x86_64-windows';
      legacy = 'win64';
    case 'win32'
      tuple = 'x86-windows';
      legacy = 'win32';
    case 'glnxa64'
      tuple = 'x86_64-linux';
      legacy = 'linux64';
    case 'maci64'
      tuple = 'x86_64-darwin';
      legacy = 'darwin64';
    case 'maca64'
      tuple = 'aarch64-darwin';
      legacy = '';
    otherwise
      if ismac()
        os = 'darwin';
      elseif ispc()
        os = 'windows';
      else
        os = 'linux';
      end
      if contains(lower(computer()), {'arm', 'aarch64'})
        tuple = ['aarch64-', os];
      else
        tuple = ['x86_64-', os];
      end
      legacy = '';
  end
  platform = tuple;
  if major == 2 && ~isempty(legacy)
    platform = legacy;
  end
end
%=============================================================================
function d = headerDirectory(name)
  % FMI headers shipped with the module, or vendored in a development tree.
  candidates = {fullfile(modulepath('nflow_fmi'), 'resources', name), ...
    fullfile(modulepath('nflow_fmi'), 'src', 'fmi4c', '3rdparty', 'fmi')};
  d = '';
  for k = 1:numel(candidates)
    if isfolder(candidates{k})
      d = candidates{k};
      return
    end
  end
  error('Nelson:nflow_fmi:noHeaders', 'The FMI headers are not found.');
end
%=============================================================================
function v = attributeOf(txt, element, name)
  v = '';
  tag = regexp(txt, ['<', element, '\b[^>]*>'], 'match', 'once');
  if isempty(tag)
    return
  end
  tok = regexp(tag, ['\s', name, '\s*=\s*"([^"]*)"'], 'tokens', 'once');
  if ~isempty(tok)
    v = tok{1};
  end
end
%=============================================================================
function removeTree(d)
  if isfolder(d)
    try
      rmdir(d, 's');
    catch
    end
  end
end
%=============================================================================
