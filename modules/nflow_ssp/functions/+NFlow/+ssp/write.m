%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function diagnostics = write(filename, pkg, varargin)
  % Write an SSP package (.ssp) or a system structure description (.ssd).
  %   NFlow.ssp.write(filename, pkg)
  %   NFlow.ssp.write(filename, pkg, 'SSPVersion', '1.0', 'Tolerant', true)
  %   diagnostics = NFlow.ssp.write(...)
  %
  % pkg is the structure returned by NFlow.ssp.read (or its ssd field).
  % Options:
  %   'SSPVersion' '1.0' or '2.0' (default: version of pkg, '2.0' if unknown)
  %   'Tolerant'  false (default): refuse SSP 2.0 content that SSP 1.0
  %               cannot represent; true: map or drop it and record it in an
  %               org.nelson.nflow annotation.
  %   'Validate'  true (default): validate the written files.
  %   'Resources' N-by-2 cell {file, pathInPackage} of files to add to the
  %               package (FMUs, extra/...).
  %   'DryRun'    false (default); true: convert in memory only, write
  %               nothing and return the diagnostics (strict-mode errors are
  %               returned as 'error' entries instead of being raised).
  narginchk(2, 12);
  filename = convertStringsToChars(filename);
  if ~ischar(filename) || isempty(filename)
    error('Nelson:nflow_ssp:invalidFilename', 'A file name (character vector or string scalar) expected.');
  end
  if ~isstruct(pkg) || ~isscalar(pkg)
    error('Nelson:nflow_ssp:invalidInput', 'An SSP structure (as returned by NFlow.ssp.read) expected.');
  end
  if isfield(pkg, 'ssd')
    doc = pkg.ssd;
    sourceDir = pkg.directory;
    isPackage = isfield(pkg, 'isPackage') && pkg.isPackage;
  elseif isfield(pkg, 'system')
    doc = pkg;
    sourceDir = '';
    if isfield(doc, 'path') && ~isempty(doc.path)
      sourceDir = fileparts(doc.path);
    end
    isPackage = false;
  else
    error('Nelson:nflow_ssp:invalidInput', 'An SSP structure (as returned by NFlow.ssp.read) expected.');
  end
  opts = parseOptions(varargin, doc);
  filename = ssp_full_path(filename);
  [outDir, outName, ext] = fileparts(filename);
  ext = lower(ext);
  if ~any(strcmp(ext, {'.ssp', '.ssd'}))
    error('Nelson:nflow_ssp:unsupportedFile', 'Unsupported file type ''%s'' (expected .ssp or .ssd).', ext);
  end
  if strcmp(ext, '.ssp')
    stage = tempname();
    if ~opts.dryRun
      mkdir(stage);
    end
    ssdRel = 'SystemStructure.ssd';
    if isPackage && isfield(pkg, 'variant') && ~isempty(pkg.variant)
      ssdRel = pkg.variant;
    end
  else
    stage = outDir;
    ssdRel = [outName, ext];
  end
  % Generate every document in memory first: nothing is written when the
  % conversion fails in strict mode.
  state = struct('files', {{}}, 'trees', {{}}, 'diags', ...
    struct('level', {}, 'code', {}, 'message', {}, 'where', {}), 'opts', opts);
  state = generateSsd(doc, ssdRel, state);
  if opts.dryRun
    if nargout > 0
      diagnostics = state.diags;
    end
    return
  end
  errors = state.diags(strcmp({state.diags.level}, 'error'));
  if ~isempty(errors)
    msg = strjoin(arrayfun(@(d) sprintf('%s: %s', d.where, d.message), errors, 'UniformOutput', false), newline);
    error('Nelson:nflow_ssp:strictConversion', ...
      'Cannot write SSP %s without losing information (use ''Tolerant'', true):\n%s', opts.version, msg);
  end
  if strcmp(ext, '.ssp') && isPackage && ~isempty(sourceDir) && isfolder(sourceDir)
    copyResources(sourceDir, stage, state.files);
  end
  for k = 1:size(opts.resources, 1)
    target = fullfile(stage, strrep(opts.resources{k, 2}, '/', filesep));
    ensureDir(fileparts(target));
    copyfile(opts.resources{k, 1}, target);
  end
  for k = 1:numel(state.files)
    target = fullfile(stage, strrep(state.files{k}, '/', filesep));
    ensureDir(fileparts(target));
    nelson.nflow.internal.sspXmlwrite(state.trees{k}, target);
  end
  if strcmp(ext, '.ssp')
    entries = listFiles(stage);
    if isfile(filename)
      delete(filename);
    end
    ensureDir(outDir);
    zip(filename, entries, stage);
  end
  diags = state.diags;
  if opts.validate
    [valid, report] = NFlow.ssp.validate(filename);
    for k = 1:numel(report)
      diags = ssp_diag(diags, report(k).level, ['validation:', report(k).check], ...
        sprintf('line %d: %s', report(k).line, report(k).message), report(k).file);
    end
    if ~valid && strcmp(opts.mode, 'strict')
      bad = report(strcmp({report.level}, 'error'));
      msg = strjoin(arrayfun(@(r) sprintf('%s:%d: %s', r.file, r.line, r.message), bad, 'UniformOutput', false), newline);
      error('Nelson:nflow_ssp:invalidOutput', 'The written SSP file is not valid:\n%s', msg);
    end
  end
  if nargout > 0
    diagnostics = diags;
  end
end
%=============================================================================
function opts = parseOptions(args, doc)
  opts = struct('version', '', 'mode', 'strict', 'validate', true, 'resources', {cell(0, 2)}, 'dryRun', false);
  if mod(numel(args), 2) ~= 0
    error('Nelson:nflow_ssp:invalidOption', 'Options must be name-value pairs.');
  end
  for k = 1:2:numel(args)
    name = lower(convertStringsToChars(args{k}));
    value = args{k + 1};
    switch name
      case 'sspversion'
        value = convertStringsToChars(value);
        if ~any(strcmp(value, {'1.0', '2.0'}))
          error('Nelson:nflow_ssp:invalidVersion', 'SSPVersion must be ''1.0'' or ''2.0''.');
        end
        opts.version = value;
      case 'tolerant'
        if ~(islogical(value) || isnumeric(value)) || ~isscalar(value)
          error('Nelson:nflow_ssp:invalidOption:tolerant', 'Tolerant must be a logical scalar.');
        end
        if value
          opts.mode = 'tolerant';
        else
          opts.mode = 'strict';
        end
      case 'validate'
        opts.validate = logical(value);
      case 'dryrun'
        if ~(islogical(value) || isnumeric(value)) || ~isscalar(value)
          error('Nelson:nflow_ssp:invalidOption:dryRun', 'DryRun must be a logical scalar.');
        end
        opts.dryRun = logical(value);
      case 'resources'
        if ~iscell(value) || (~isempty(value) && size(value, 2) ~= 2)
          error('Nelson:nflow_ssp:invalidOption:resources', 'Resources must be an N-by-2 cell {file, pathInPackage}.');
        end
        opts.resources = value;
      otherwise
        error('Nelson:nflow_ssp:invalidOption:unknown', 'Unknown option ''%s''.', args{k});
    end
  end
  if isempty(opts.version)
    if isfield(doc, 'version') && any(strcmp(doc.version, {'1.0', '2.0'}))
      opts.version = doc.version;
    else
      opts.version = '2.0';
    end
  end
end
%=============================================================================
function state = addFile(state, rel, tree)
  rel = normalizeRel(rel);
  if any(strcmp(state.files, rel))
    return
  end
  state.files{end + 1} = rel;
  state.trees{end + 1} = tree;
end
%=============================================================================
function rel = normalizeRel(rel)
  rel = strrep(rel, '\', '/');
  parts = strsplit(rel, '/');
  out = {};
  for k = 1:numel(parts)
    p = parts{k};
    if isempty(p) || strcmp(p, '.')
      continue
    end
    if strcmp(p, '..') && ~isempty(out) && ~strcmp(out{end}, '..')
      out(end) = [];
    else
      out{end + 1} = p; %#ok<AGROW>
    end
  end
  rel = strjoin(out, '/');
end
%=============================================================================
function rel = relativeTo(baseRel, uri)
  % Location of a relative URI, relative to the folder of baseRel.
  uri = strtok(uri, '#');
  baseDir = fileparts(baseRel);
  if isempty(baseDir)
    rel = normalizeRel(uri);
  else
    rel = normalizeRel([baseDir, '/', uri]);
  end
end
%=============================================================================
function tf = isLocalRelative(uri)
  tf = ~isempty(uri) && isempty(regexp(uri, '^[A-Za-z][A-Za-z0-9+.-]+:', 'once')) && uri(1) ~= '/';
end
%=============================================================================
function state = generateSsd(doc, ssdRel, state)
  tree = ssp_build_document('ssd', doc, state.opts.version);
  [tree, d] = ssp_convert_tree(tree, state.opts.version, state.opts.mode, ssdRel);
  state.diags = appendDiags(state.diags, d);
  state = addFile(state, ssdRel, tree);
  state = generateSystem(doc.system, ssdRel, state);
end
%=============================================================================
function state = generateSystem(sys, ssdRel, state)
  state = generateBindings(sys.parameterBindings, ssdRel, state);
  for k = 1:numel(sys.signalDictionaries)
    d = sys.signalDictionaries(k);
    if ~isempty(d.source) && isstruct(d.dictionary) && strcmpi(d.sourceBase, 'SSD') && isLocalRelative(d.source)
      state = generateAux('ssb', d.dictionary, relativeTo(ssdRel, d.source), state);
    end
  end
  for k = 1:numel(sys.elements)
    e = sys.elements(k);
    state = generateBindings(e.parameterBindings, ssdRel, state);
    if strcmp(e.kind, 'System') && ~isempty(e.system)
      state = generateSystem(e.system, ssdRel, state);
    elseif strcmp(e.kind, 'Component') && isstruct(e.document) && ~isempty(e.document) ...
        && strcmp(ssp_component_kind(e), 'ssd') && isLocalRelative(e.source)
      state = generateSsd(e.document, relativeTo(ssdRel, e.source), state);
    end
  end
end
%=============================================================================
function state = generateBindings(bindings, ssdRel, state)
  for k = 1:numel(bindings)
    b = bindings(k);
    if ~isempty(b.source) && isstruct(b.values) && strcmpi(b.sourceBase, 'SSD') && isLocalRelative(b.source)
      state = generateAux('ssv', b.values, relativeTo(ssdRel, b.source), state);
    end
    if ~isempty(b.mappingSource) && isstruct(b.mapping) && strcmpi(b.mappingSourceBase, 'SSD') ...
        && isLocalRelative(b.mappingSource)
      state = generateAux('ssm', b.mapping, relativeTo(ssdRel, b.mappingSource), state);
    end
  end
end
%=============================================================================
function state = generateAux(kind, obj, rel, state)
  if strncmp(rel, '..', 2)
    state.diags = ssp_diag(state.diags, 'warning', 'outsidePackage', ...
      sprintf('Referenced file outside the package not rewritten: %s', rel), rel);
    return
  end
  tree = ssp_build_document(kind, obj, state.opts.version);
  [tree, d] = ssp_convert_tree(tree, state.opts.version, state.opts.mode, rel);
  state.diags = appendDiags(state.diags, d);
  state = addFile(state, rel, tree);
end
%=============================================================================
function diags = appendDiags(diags, d)
  if isempty(d)
    return
  end
  if isempty(diags)
    diags = d;
  else
    diags = [diags, d];
  end
end
%=============================================================================
function copyResources(sourceDir, stage, generated)
  files = listFiles(sourceDir);
  for k = 1:numel(files)
    rel = files{k};
    if any(strcmp(generated, rel))
      continue
    end
    target = fullfile(stage, strrep(rel, '/', filesep));
    ensureDir(fileparts(target));
    copyfile(fullfile(sourceDir, strrep(rel, '/', filesep)), target);
  end
end
%=============================================================================
function ensureDir(d)
  if ~isempty(d) && ~isfolder(d)
    mkdir(d);
  end
end
%=============================================================================
function files = listFiles(directory)
  files = {};
  stack = {''};
  while ~isempty(stack)
    rel = stack{end};
    stack(end) = [];
    d = dir(fullfile(directory, rel));
    for k = 1:numel(d)
      if any(strcmp(d(k).name, {'.', '..'}))
        continue
      end
      if isempty(rel)
        r = d(k).name;
      else
        r = [rel, '/', d(k).name];
      end
      if d(k).isdir
        stack{end + 1} = r; %#ok<AGROW>
      else
        files{end + 1} = r; %#ok<AGROW>
      end
    end
  end
  files = sort(files);
end
%=============================================================================
