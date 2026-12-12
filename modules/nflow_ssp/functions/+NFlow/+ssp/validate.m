%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [valid, report] = validate(filename)
  % Validate an SSP file against the SSP XML schemas and the structural rules.
  %   valid = NFlow.ssp.validate(filename)
  %   [valid, report] = NFlow.ssp.validate(filename)
  %
  % filename is an .ssp package or an .ssd, .ssv, .ssm or .ssb file. Each
  % XML document is checked against the schema matching its root element and
  % its version attribute (1.0 or 2.0). System structures are also checked
  % for unique names and connections to existing connectors.
  narginchk(1, 1);
  filename = convertStringsToChars(filename);
  if ~ischar(filename) || isempty(filename)
    error('Nelson:nflow_ssp:invalidFilename', 'A file name (character vector or string scalar) expected.');
  end
  if ~isfile(filename)
    error('Nelson:nflow_ssp:fileNotFound', 'File not found: %s', filename);
  end
  filename = ssp_full_path(filename);
  report = struct('file', {}, 'level', {}, 'line', {}, 'column', {}, 'message', {}, 'check', {});
  [~, ~, ext] = fileparts(filename);
  if strcmpi(ext, '.ssp')
    directory = tempname();
    mkdir(directory);
    try
      unzip(filename, directory);
    catch ex
      report = addIssue(report, filename, 'error', 0, 0, ['Cannot extract the package: ', ex.message], 'package');
      valid = false;
      return
    end
    if ~isfile(fullfile(directory, 'SystemStructure.ssd'))
      report = addIssue(report, 'SystemStructure.ssd', 'error', 0, 0, ...
        'The package has no SystemStructure.ssd at its root.', 'package');
    end
    files = listXmlFiles(directory);
    for k = 1:numel(files)
      report = validateOne(fullfile(directory, strrep(files{k}, '/', filesep)), files{k}, report);
    end
  else
    [~, n, e] = fileparts(filename);
    report = validateOne(filename, [n, e], report);
  end
  valid = ~any(strcmp({report.level}, 'error'));
end
%=============================================================================
function report = validateOne(path, label, report)
  try
    tree = nelson.nflow.internal.sspXmlread(path);
  catch ex
    report = addIssue(report, label, 'error', 0, 0, ex.message, 'xml');
    return
  end
  root = ssp_local(tree);
  switch root
    case 'SystemStructureDescription'
      schema = 'SystemStructureDescription.xsd';
      nsKind = 'ssd';
    case 'ParameterSet'
      schema = 'SystemStructureParameterValues.xsd';
      nsKind = 'ssv';
    case 'ParameterMapping'
      schema = 'SystemStructureParameterMapping.xsd';
      nsKind = 'ssm';
    case 'SignalDictionary'
      schema = 'SystemStructureSignalDictionary.xsd';
      nsKind = 'ssb';
    otherwise
      report = addIssue(report, label, 'error', tree.line, 0, ...
        sprintf('Unknown SSP root element ''%s''.', tree.tag), 'xml');
      return
  end
  if ~strcmp(tree.ns, ssp_ns(nsKind))
    report = addIssue(report, label, 'error', tree.line, 0, ...
      sprintf('Root element ''%s'' must be in namespace %s.', root, ssp_ns(nsKind)), 'xml');
    return
  end
  version = ssp_attr(tree, 'version');
  schemaVersion = ssp_schema_version(version);
  if isempty(schemaVersion)
    report = addIssue(report, label, 'error', tree.line, 0, ...
      sprintf('Unsupported SSP version ''%s'' (supported: 1.0 and 2.0).', version), 'version');
    return
  end
  xsd = fullfile(modulepath('nflow_ssp'), 'resources', 'schema', schemaVersion, schema);
  [~, issues] = nelson.nflow.internal.sspXsdvalidate(path, xsd);
  for k = 1:numel(issues)
    report = addIssue(report, label, issues(k).level, issues(k).line, issues(k).column, ...
      strtrim(issues(k).message), 'schema');
  end
  if strcmp(root, 'SystemStructureDescription')
    try
      doc = ssp_parse_ssd(tree, path);
      report = checkSystem(doc.system, doc.version, label, report, doc.name);
    catch ex
      report = addIssue(report, label, 'error', tree.line, 0, ex.message, 'structure');
    end
  end
end
%=============================================================================
function report = checkSystem(sys, version, label, report, where)
  names = {sys.elements.name};
  report = checkUnique(names, 'element', sys.node, label, report, where);
  report = checkUnique({sys.connectors.name}, 'connector', sys.node, label, report, where);
  for k = 1:numel(sys.elements)
    e = sys.elements(k);
    report = checkUnique({e.connectors.name}, 'connector', e.node, label, report, [where, '.', e.name]);
    if strcmp(e.kind, 'System') && ~isempty(e.system)
      report = checkSystem(e.system, version, label, report, [where, '.', e.name]);
    end
    if strcmp(version, '1.0') && strcmp(e.kind, 'Component') && isempty(e.source)
      report = addIssue(report, label, 'error', e.node.line, 0, ...
        sprintf('%s.%s: a component needs a source in SSP 1.0.', where, e.name), 'structure');
    end
  end
  for k = 1:numel(sys.connections)
    c = sys.connections(k);
    report = checkEndpoint(sys, c.startElement, c.startConnector, c.node, label, report, where);
    report = checkEndpoint(sys, c.endElement, c.endConnector, c.node, label, report, where);
  end
end
%=============================================================================
function report = checkEndpoint(sys, elementName, connectorName, node, label, report, where)
  if isempty(elementName)
    connectors = {sys.connectors.name};
    owner = where;
  else
    idx = find(strcmp({sys.elements.name}, elementName), 1);
    if isempty(idx)
      report = addIssue(report, label, 'error', node.line, 0, ...
        sprintf('%s: connection refers to unknown element ''%s''.', where, elementName), 'structure');
      return
    end
    e = sys.elements(idx);
    connectors = {e.connectors.name};
    owner = [where, '.', elementName];
    if strcmp(e.kind, 'Component') && isempty(connectors)
      % Connectors of a component may be left to its source (FMU description).
      return
    end
  end
  if ~any(strcmp(connectors, connectorName))
    report = addIssue(report, label, 'error', node.line, 0, ...
      sprintf('%s: connection refers to unknown connector ''%s''.', owner, connectorName), 'structure');
  end
end
%=============================================================================
function report = checkUnique(names, what, node, label, report, where)
  [u, ~, j] = unique(names);
  counts = accumarray(j(:), 1);
  dup = u(counts > 1);
  for k = 1:numel(dup)
    report = addIssue(report, label, 'error', node.line, 0, ...
      sprintf('%s: duplicate %s name ''%s''.', where, what, dup{k}), 'structure');
  end
end
%=============================================================================
function report = addIssue(report, file, level, line, column, message, check)
  report(end + 1) = struct('file', file, 'level', level, 'line', double(line), ...
    'column', double(column), 'message', message, 'check', check);
end
%=============================================================================
function files = listXmlFiles(directory)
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
      [~, ~, e] = fileparts(r);
      if d(k).isdir
        if ~strncmp(r, 'extra', 5)
          stack{end + 1} = r; %#ok<AGROW>
        end
      elseif any(strcmpi(e, {'.ssd', '.ssv', '.ssm', '.ssb'}))
        files{end + 1} = r; %#ok<AGROW>
      end
    end
  end
  files = sort(files);
end
%=============================================================================
