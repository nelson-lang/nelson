%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function pkg = read(filename, varargin)
  % Read an SSP package (.ssp) or a system structure description (.ssd).
  %   pkg = NFlow.ssp.read(filename)
  %   pkg = NFlow.ssp.read(filename, 'Variant', 'Other.ssd')
  %
  % For a package, pkg.directory is the folder the package was extracted to
  % and pkg.resources lists its files (paths relative to that folder).
  %
  % SSP 1.0 and 2.0 documents are supported. External parameter values,
  % parameter mappings, signal dictionaries and nested system structures
  % are loaded recursively.
  narginchk(1, 3);
  filename = convertStringsToChars(filename);
  if ~ischar(filename) || isempty(filename)
    error('Nelson:nflow_ssp:invalidFilename', 'A file name (character vector or string scalar) expected.');
  end
  variant = '';
  if nargin > 1
    if nargin ~= 3 || ~strcmpi(convertStringsToChars(varargin{1}), 'Variant')
      error('Nelson:nflow_ssp:invalidOption:readUsage', 'Usage: NFlow.ssp.read(filename, ''Variant'', name).');
    end
    variant = convertStringsToChars(varargin{2});
  end
  if ~isfile(filename)
    error('Nelson:nflow_ssp:fileNotFound', 'File not found: %s', filename);
  end
  filename = ssp_full_path(filename);
  [~, ~, ext] = fileparts(filename);
  ext = lower(ext);
  directory = '';
  variants = {};
  switch ext
    case '.ssp'
      directory = tempname();
      mkdir(directory);
      try
        unzip(filename, directory);
      catch ex
        error('Nelson:nflow_ssp:invalidPackage', 'Cannot extract the SSP package %s: %s', filename, ex.message);
      end
      d = dir(fullfile(directory, '*.ssd'));
      variants = sort({d.name});
      if isempty(variant)
        variant = 'SystemStructure.ssd';
      end
      if ~any(strcmp(variants, variant))
        if strcmp(variant, 'SystemStructure.ssd')
          error('Nelson:nflow_ssp:missingSystemStructure', ...
            'The SSP package has no SystemStructure.ssd at its root: %s', filename);
        end
        error('Nelson:nflow_ssp:unknownVariant', 'Unknown variant ''%s''. Available: %s', ...
          variant, strjoin(variants, ', '));
      end
      ssdPath = fullfile(directory, variant);
    case '.ssd'
      if ~isempty(variant)
        error('Nelson:nflow_ssp:invalidOption:readVariant', 'The ''Variant'' option applies to .ssp packages only.');
      end
      directory = fileparts(filename);
      [~, n, e] = fileparts(filename);
      variant = [n, e];
      variants = {variant};
      ssdPath = filename;
    otherwise
      error('Nelson:nflow_ssp:unsupportedFile', 'Unsupported file type ''%s'' (expected .ssp or .ssd).', ext);
  end
  diags = struct('level', {}, 'code', {}, 'message', {}, 'where', {});
  [doc, diags] = ssp_load_document(ssdPath, diags);
  resources = {};
  if strcmp(ext, '.ssp')
    resources = listResources(directory);
  end
  pkg = struct();
  pkg.filename = filename;
  pkg.directory = directory;
  pkg.isPackage = strcmp(ext, '.ssp');
  pkg.version = doc.version;
  pkg.variant = variant;
  pkg.variants = variants;
  pkg.ssd = doc;
  pkg.resources = resources;
  pkg.diagnostics = diags;
end
%=============================================================================
function files = listResources(directory)
  files = {};
  if isempty(directory)
    return
  end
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
