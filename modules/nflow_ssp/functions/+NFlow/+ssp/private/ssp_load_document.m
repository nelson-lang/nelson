%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [doc, diags] = ssp_load_document(ssdPath, diags, depth, stack)
  % Parse an .ssd file and load everything it references: parameter values
  % (.ssv), parameter mappings (.ssm), signal dictionaries (.ssb) and nested
  % system structures (.ssd and .ssp components), recursively.
  if nargin < 2
    diags = struct([]);
  end
  if nargin < 3
    depth = 0;
  end
  if nargin < 4
    stack = {};
  end
  key = lower(strrep(ssdPath, '\', '/'));
  if any(strcmp(stack, key))
    error('Nelson:nflow_ssp:cyclicReference', 'Cyclic reference to the system structure: %s', ssdPath);
  end
  stack{end + 1} = key;
  tree = nelson.nflow.internal.sspXmlread(ssdPath);
  if ~strcmp(ssp_local(tree), 'SystemStructureDescription') || ~strcmp(tree.ns, ssp_ns('ssd'))
    error('Nelson:nflow_ssp:notSystemStructure', ...
      'Not an SSP system structure description (expected ssd:SystemStructureDescription): %s', ssdPath);
  end
  doc = ssp_parse_ssd(tree, ssdPath);
  if isempty(doc.version)
    diags = ssp_diag(diags, 'error', 'unsupportedVersion', ...
      sprintf('Unsupported SSP version ''%s'' (supported: 1.0 and 2.0).', doc.versionAttribute), ssdPath);
  end
  annotations = ssp_kid(tree, 'Annotations', 'ssd');
  for k = 1:numel(ssp_kids(annotations, 'Annotation', 'ssc'))
    a = ssp_kids(annotations, 'Annotation', 'ssc');
    if strcmp(ssp_attr(a{k}, 'type'), 'org.nelson.nflow') && ~isempty(ssp_kids(a{k}, 'Downgrade'))
      diags = ssp_diag(diags, 'info', 'downgradeRecord', ...
        'SSP 2.0 content recorded by a 1.0 export: writing SSP 2.0 restores it.', ssdPath);
    end
  end
  baseDir = fileparts(ssdPath);
  [doc.system, diags] = loadSystem(doc.system, baseDir, diags, depth, stack, ssdPath);
end
%=============================================================================
function [sys, diags] = loadSystem(sys, baseDir, diags, depth, stack, where)
  [sys.parameterBindings, diags] = loadBindings(sys.parameterBindings, baseDir, '', diags, where);
  for k = 1:numel(sys.signalDictionaries)
    d = sys.signalDictionaries(k);
    if isempty(d.dictionary) && ~isempty(d.source)
      file = ssp_resolve_uri(baseDir, d.source);
      if isfile(file)
        sys.signalDictionaries(k).dictionary = ssp_parse_ssb(nelson.nflow.internal.sspXmlread(file));
      else
        diags = ssp_diag(diags, 'error', 'missingSource', ...
          sprintf('Signal dictionary not found: %s', d.source), where);
      end
    end
  end
  for k = 1:numel(sys.elements)
    e = sys.elements(k);
    elementWhere = [where, '/', e.name];
    componentFile = '';
    if strcmp(e.kind, 'Component') && ~isempty(e.source)
      [componentFile, fragment] = ssp_resolve_uri(baseDir, e.source);
      e.source = strrep(e.source, '\', '/');
    end
    [e.parameterBindings, diags] = loadBindings(e.parameterBindings, baseDir, componentFile, diags, elementWhere);
    switch e.kind
      case 'System'
        [e.system, diags] = loadSystem(e.system, baseDir, diags, depth, stack, elementWhere);
      case 'Component'
        kind = ssp_component_kind(e);
        if any(strcmp(kind, {'ssd', 'ssp'}))
          if ~isfile(componentFile)
            diags = ssp_diag(diags, 'error', 'missingSource', ...
              sprintf('Nested system structure not found: %s', e.source), elementWhere);
          elseif depth > 32
            diags = ssp_diag(diags, 'error', 'nestingTooDeep', 'System structures are nested too deeply.', elementWhere);
          else
            nestedSsd = componentFile;
            if strcmp(kind, 'ssp')
              extractDir = tempname();
              mkdir(extractDir);
              unzip(componentFile, extractDir);
              variant = 'SystemStructure.ssd';
              if ~isempty(fragment) && fragment(1) ~= '#' && ~isempty(regexp(fragment, '\.ssd$', 'once'))
                variant = fragment;
              end
              nestedSsd = fullfile(extractDir, variant);
              if ~isfile(nestedSsd)
                diags = ssp_diag(diags, 'error', 'missingVariant', ...
                  sprintf('Nested package has no %s: %s', variant, e.source), elementWhere);
                nestedSsd = '';
              end
            end
            if ~isempty(nestedSsd)
              [nested, diags] = ssp_load_document(nestedSsd, diags, depth + 1, stack);
              e.document = nested;
            end
          end
        elseif ~isempty(regexp(e.source, '^[A-Za-z][A-Za-z0-9+.-]+://', 'once')) && ~strncmpi(e.source, 'file:', 5)
          diags = ssp_diag(diags, 'info', 'externalSource', ...
            sprintf('Component source is not a local file: %s', e.source), elementWhere);
        elseif any(strcmp(kind, {'fmu', 'unknown'})) && ~isempty(componentFile) && ~isfile(componentFile) && ~isfolder(componentFile)
          diags = ssp_diag(diags, 'warning', 'missingSource', ...
            sprintf('Component source not found: %s', e.source), elementWhere);
        end
    end
    sys.elements(k) = e;
  end
end
%=============================================================================
function [bindings, diags] = loadBindings(bindings, baseDir, componentFile, diags, where)
  for k = 1:numel(bindings)
    b = bindings(k);
    if isempty(b.values) && ~isempty(b.source)
      file = bindingFile(b.source, b.sourceBase, baseDir, componentFile);
      if isfile(file)
        b.values = ssp_parse_ssv(nelson.nflow.internal.sspXmlread(file));
      else
        diags = ssp_diag(diags, 'error', 'missingSource', ...
          sprintf('Parameter values not found: %s', b.source), where);
      end
    end
    if isempty(b.mapping) && ~isempty(b.mappingSource)
      file = bindingFile(b.mappingSource, b.mappingSourceBase, baseDir, componentFile);
      if isfile(file)
        b.mapping = ssp_parse_ssm(nelson.nflow.internal.sspXmlread(file));
      else
        diags = ssp_diag(diags, 'error', 'missingSource', ...
          sprintf('Parameter mapping not found: %s', b.mappingSource), where);
      end
    end
    bindings(k) = b;
  end
end
%=============================================================================
function file = bindingFile(source, sourceBase, baseDir, componentFile)
  % sourceBase="component" resolves the URI inside the component source (an
  % FMU or a nested package archive); otherwise relative to the SSD.
  if strcmpi(sourceBase, 'component') && ~isempty(componentFile) && isfile(componentFile)
    extractDir = tempname();
    mkdir(extractDir);
    unzip(componentFile, extractDir);
    file = ssp_resolve_uri(extractDir, source);
  else
    file = ssp_resolve_uri(baseDir, source);
  end
end
%=============================================================================
