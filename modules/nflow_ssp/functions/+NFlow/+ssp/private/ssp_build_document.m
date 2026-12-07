%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tree = ssp_build_document(kind, obj, version)
  % Build the XML tree of an SSP document from its object model.
  %   kind is 'ssd' (system structure), 'ssv' (parameter set), 'ssm'
  %   (parameter mapping) or 'ssb' (signal dictionary); obj is the struct
  %   returned by the matching ssp_parse_* function (or built by hand).
  %   version is the version attribute to write ('1.0' or '2.0').
  %
  % Known content is regenerated from the struct fields. Content the object
  % model does not represent (annotations, metadata, signatures, unknown
  % attributes and namespace declarations) is copied from obj.node, the tree
  % the object was read from, when there is one.
  switch kind
    case 'ssd'
      tree = buildSsd(obj, version);
    case 'ssv'
      tree = buildSsv(obj, version);
    case 'ssm'
      tree = buildSsm(obj, version);
    case 'ssb'
      tree = buildSsb(obj, version);
    otherwise
      error('Nelson:nflow_ssp:invalidKind', 'Unknown SSP document kind: %s', kind);
  end
  tree.nsdecl = mergeDecl(standardDecl(kind), tree.nsdecl);
  orig = origNode(obj);
  if ~isempty(orig)
    tree = keepText(tree, orig);
  end
end
%=============================================================================
function node = keepText(node, orig)
  % Keep the original text of numbers that did not change (1.0 stays 1.0)
  % and the default-valued attributes the original document wrote.
  defaults = {'rotation', 0; 'iconRotation', 0; 'iconFlip', 0; 'iconFixedAspectRatio', 0; ...
    'factor', 1; 'offset', 0; 'kg', 0; 'm', 0; 's', 0; 'A', 0; 'K', 0; 'mol', 0; 'cd', 0; 'rad', 0; ...
    'suppressUnitConversion', 0};
  for k = 1:size(orig.attributes, 1)
    name = orig.attributes{k, 1};
    text = orig.attributes{k, 2};
    idx = find(strcmp(node.attributes(:, 1), name), 1);
    if isempty(idx)
      d = find(strcmp(defaults(:, 1), name), 1);
      if ~isempty(d) && isequal(numberOf(text), defaults{d, 2})
        node.attributes(end + 1, :) = {name, text};
      end
    elseif ~strcmp(node.attributes{idx, 2}, text)
      a = numberOf(node.attributes{idx, 2});
      b = numberOf(text);
      if ~isempty(a) && isequal(a, b)
        node.attributes{idx, 2} = text;
      end
    end
  end
  [newKeys, newIdx] = childKeys(node);
  [origKeys, origIdx] = childKeys(orig);
  for k = 1:numel(newKeys)
    j = find(strcmp(origKeys, newKeys{k}), 1);
    if ~isempty(j)
      node.children{newIdx(k)} = keepText(node.children{newIdx(k)}, orig.children{origIdx(j)});
    end
  end
end
%=============================================================================
function v = numberOf(text)
  % Numeric value of an attribute text ([] when it is not a number list).
  v = [];
  if ~ischar(text) || isempty(text)
    return
  end
  t = lower(strtrim(text));
  if strcmp(t, 'true')
    v = 1;
    return
  elseif strcmp(t, 'false')
    v = 0;
    return
  end
  if isempty(regexp(t, '^[-+0-9.einaf\s]+$', 'once'))
    return
  end
  v = ssp_str2num(t);
  if any(isnan(v)) && ~contains(t, 'nan')
    v = [];
  end
end
%=============================================================================
function [keys, idx] = childKeys(node)
  keys = {};
  idx = [];
  counts = struct();
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) == '#'
      continue
    end
    local = ssp_local(c);
    name = ssp_attr(c, 'name', '');
    if ~isempty(name)
      key = [c.ns, '|', local, '|', name];
    else
      f = validField(local);
      if isfield(counts, f)
        counts.(f) = counts.(f) + 1;
      else
        counts.(f) = 1;
      end
      key = sprintf('%s|%s|#%d', c.ns, local, counts.(f));
    end
    keys{end + 1} = key; %#ok<AGROW>
    idx(end + 1) = k; %#ok<AGROW>
  end
end
%=============================================================================
function decl = standardDecl(kind)
  decl = {kind, ssp_ns(kind); 'ssc', ssp_ns('ssc')};
  if strcmp(kind, 'ssd')
    decl = [decl; {'ssv', ssp_ns('ssv'); 'ssm', ssp_ns('ssm'); 'ssb', ssp_ns('ssb')}];
  end
end
%=============================================================================
function decl = mergeDecl(standard, original)
  % Original declarations are kept unless they rebind a standard prefix.
  decl = standard;
  for k = 1:size(original, 1)
    if ~any(strcmp(decl(:, 1), original{k, 1})) && ~any(strcmp(decl(:, 2), original{k, 2}) & strcmp(decl(:, 1), original{k, 1}))
      decl(end + 1, :) = original(k, :); %#ok<AGROW>
    end
  end
end
%=============================================================================
function v = field(s, name, default)
  if isstruct(s) && isfield(s, name) && ~isempty(s.(name))
    v = s.(name);
  else
    v = default;
  end
end
%=============================================================================
function n = origNode(s)
  n = [];
  if isstruct(s) && isfield(s, 'node') && isstruct(s.node) && ~isempty(s.node)
    n = s.node;
  end
end
%=============================================================================
function tf = origHas(orig, name)
  tf = ~isempty(orig) && any(strcmp(orig.attributes(:, 1), name));
end
%=============================================================================
function node = merge(node, orig, managed, order)
  % Copy into node what the object model does not represent: attributes not
  % managed by the builder, Annotations / MetaData / Signature children and
  % elements of foreign namespaces. Children are then sorted in schema order.
  if ~isempty(orig)
    for k = 1:size(orig.attributes, 1)
      name = orig.attributes{k, 1};
      if strncmp(name, 'xmlns', 5) || any(strcmp(managed, name)) || any(strcmp(node.attributes(:, 1), name))
        continue
      end
      node.attributes(end + 1, :) = orig.attributes(k, :);
    end
    % Attributes written empty in the original (description="", ...) are
    % kept when the object model has no value for them either.
    for k = 1:size(orig.attributes, 1)
      name = orig.attributes{k, 1};
      if isempty(orig.attributes{k, 2}) && any(strcmp(managed, name)) && ~any(strcmp(node.attributes(:, 1), name))
        node.attributes(end + 1, :) = orig.attributes(k, :);
      end
    end
    node.nsdecl = mergeDecl(node.nsdecl, orig.nsdecl);
    kept = {};
    for k = 1:numel(orig.children)
      c = orig.children{k};
      if c.tag(1) == '#'
        continue
      end
      local = ssp_local(c);
      if any(strcmp(local, {'Annotations', 'MetaData', 'Signature'})) || ~isSspNamespace(c.ns)
        kept{end + 1} = c; %#ok<AGROW>
      end
    end
    node.children = mergeAnnotations(node.children, kept);
  end
  node.children = sortChildren(node.children, order);
end
%=============================================================================
function tf = isSspNamespace(ns)
  tf = strncmp(ns, 'http://ssp-standard.org/', 24);
end
%=============================================================================
function children = mergeAnnotations(children, kept)
  builtIdx = 0;
  for k = 1:numel(children)
    if strcmp(ssp_local(children{k}), 'Annotations')
      builtIdx = k;
    end
  end
  for k = 1:numel(kept)
    c = kept{k};
    if builtIdx > 0 && strcmp(ssp_local(c), 'Annotations')
      built = children{builtIdx};
      types = cellfun(@(a) ssp_attr(a, 'type'), built.children, 'UniformOutput', false);
      merged = {};
      for i = 1:numel(c.children)
        a = c.children{i};
        if a.tag(1) == '#' || ~any(strcmp(types, ssp_attr(a, 'type')))
          merged{end + 1} = a; %#ok<AGROW>
        end
      end
      c.children = [merged, built.children];
      children{builtIdx} = c;
    else
      children{end + 1} = c; %#ok<AGROW>
    end
  end
end
%=============================================================================
function children = sortChildren(children, order)
  rank = zeros(1, numel(children));
  for k = 1:numel(children)
    r = find(strcmp(order, ssp_local(children{k})), 1);
    if isempty(r)
      r = numel(order) + 1;
    end
    rank(k) = r;
  end
  [~, idx] = sort(rank * (numel(children) + 1) + (1:numel(children)));
  children = children(idx);
end
%=============================================================================
function n = el(prefix, local, attrs, children)
  if nargin < 3
    attrs = cell(0, 2);
  end
  if nargin < 4
    children = {};
  end
  n = ssp_node([prefix, ':', local], ssp_ns(prefix), attrs, children);
end
%=============================================================================
function children = addIf(children, node)
  if ~isempty(node)
    children{end + 1} = node;
  end
end
%=============================================================================
function attrs = optAttr(attrs, name, value, default, orig)
  % Add an attribute unless it has its default value and was not written in
  % the original document.
  if isnumeric(value) || islogical(value)
    isDefault = isequal(value, default) || (isnumeric(value) && isscalar(value) && isnan(value));
  else
    isDefault = strcmp(value, default);
  end
  if ~isDefault || origHas(orig, name)
    if isnumeric(value) && isscalar(value) && isnan(value)
      return
    end
    attrs(end + 1, :) = {name, value};
  end
end
%=============================================================================
% System structure description
%=============================================================================
function root = buildSsd(doc, version)
  orig = origNode(doc);
  attrs = {'version', version; 'name', field(doc, 'name', ''); 'id', field(doc, 'id', ''); ...
    'description', field(doc, 'description', '')};
  if isempty(attrs{2, 2})
    attrs{2, 2} = field(field(doc, 'system', struct()), 'name', 'system');
  end
  children = {buildSystem(doc.system, 'System', [])};
  children = addIf(children, buildEnumerations(field(doc, 'enumerations', []), 'ssd'));
  children = addIf(children, buildUnits(field(doc, 'units', []), 'ssd'));
  de = field(doc, 'defaultExperiment', []);
  if isstruct(de) && field(de, 'present', false)
    deAttrs = cell(0, 2);
    deAttrs = optAttr(deAttrs, 'startTime', field(de, 'startTime', NaN), NaN, []);
    deAttrs = optAttr(deAttrs, 'stopTime', field(de, 'stopTime', NaN), NaN, []);
    deNode = merge(el('ssd', 'DefaultExperiment', deAttrs), origNode(de), {'startTime', 'stopTime'}, {'Annotations'});
    children{end + 1} = deNode;
  end
  root = el('ssd', 'SystemStructureDescription', attrs, children);
  root = merge(root, orig, {'version', 'name', 'id', 'description'}, ...
    {'System', 'Enumerations', 'Units', 'DefaultExperiment', 'MetaData', 'Signature', 'Annotations'});
end
%=============================================================================
function node = buildSystem(sys, ~, elementGeometry)
  orig = origNode(sys);
  attrs = {'name', field(sys, 'name', ''); 'id', field(sys, 'id', ''); 'description', field(sys, 'description', '')};
  children = {};
  children = addIf(children, buildConnectors(field(sys, 'connectors', [])));
  if isempty(elementGeometry)
    elementGeometry = field(sys, 'elementGeometry', []);
  end
  children = addIf(children, buildElementGeometry(elementGeometry));
  children = addIf(children, buildBindings(field(sys, 'parameterBindings', [])));
  elements = field(sys, 'elements', []);
  if ~isempty(elements)
    list = cell(1, numel(elements));
    for k = 1:numel(elements)
      list{k} = buildElement(elements(k));
    end
    children{end + 1} = el('ssd', 'Elements', {}, list);
  end
  connections = field(sys, 'connections', []);
  if ~isempty(connections)
    list = cell(1, numel(connections));
    for k = 1:numel(connections)
      list{k} = buildConnection(connections(k));
    end
    children{end + 1} = el('ssd', 'Connections', {}, list);
  end
  children = addIf(children, buildDictionaries(field(sys, 'signalDictionaries', [])));
  g = field(sys, 'geometry', []);
  if isstruct(g) && ~isempty(g)
    children{end + 1} = el('ssd', 'SystemGeometry', {'x1', g.x1; 'y1', g.y1; 'x2', g.x2; 'y2', g.y2});
  end
  notes = field(sys, 'notes', []);
  if ~isempty(notes)
    list = cell(1, numel(notes));
    for k = 1:numel(notes)
      n = notes(k);
      list{k} = merge(el('ssd', 'Note', {'x1', n.x1; 'y1', n.y1; 'x2', n.x2; 'y2', n.y2; 'text', n.text}), ...
        origNode(n), {'x1', 'y1', 'x2', 'y2', 'text'}, {});
    end
    children{end + 1} = el('ssd', 'GraphicalElements', {}, list);
  end
  node = el('ssd', 'System', attrs, children);
  node = merge(node, orig, {'name', 'id', 'description'}, ...
    {'Connectors', 'ElementGeometry', 'ParameterBindings', 'MetaData', 'Signature', 'Elements', ...
    'Connections', 'SignalDictionaries', 'SystemGeometry', 'GraphicalElements', 'Annotations'});
end
%=============================================================================
function node = buildElement(e)
  orig = origNode(e);
  switch e.kind
    case 'System'
      sys = e.system;
      if isempty(sys)
        sys = struct('name', e.name);
      end
      sys.name = e.name;
      node = buildSystem(sys, 'System', field(e, 'geometry', []));
      return
    case 'Component'
      attrs = {'name', e.name};
      attrs = optAttr(attrs, 'type', field(e, 'type', ''), 'application/x-fmu-sharedlibrary', orig);
      if ~isempty(field(e, 'source', ''))
        attrs(end + 1, :) = {'source', e.source};
      end
      attrs = optAttr(attrs, 'implementation', field(e, 'implementation', 'any'), 'any', orig);
      managed = {'name', 'type', 'source', 'implementation', 'id', 'description'};
    case 'SignalDictionaryReference'
      attrs = {'name', e.name; 'dictionary', field(e, 'dictionary', '')};
      managed = {'name', 'dictionary', 'id', 'description'};
    otherwise
      error('Nelson:nflow_ssp:invalidElement', 'Unknown element kind: %s', e.kind);
  end
  attrs = [attrs; {'id', field(e, 'id', ''); 'description', field(e, 'description', '')}];
  children = {};
  children = addIf(children, buildConnectors(field(e, 'connectors', [])));
  children = addIf(children, buildElementGeometry(field(e, 'geometry', [])));
  children = addIf(children, buildBindings(field(e, 'parameterBindings', [])));
  node = el('ssd', e.kind, attrs, children);
  node = merge(node, orig, managed, ...
    {'Connectors', 'ElementGeometry', 'ParameterBindings', 'MetaData', 'Signature', 'Annotations'});
end
%=============================================================================
function node = buildElementGeometry(g)
  node = [];
  if ~isstruct(g) || isempty(g)
    return
  end
  attrs = {'x1', g.x1; 'y1', g.y1; 'x2', g.x2; 'y2', g.y2};
  attrs = optAttr(attrs, 'rotation', field(g, 'rotation', 0), 0, []);
  attrs = optAttr(attrs, 'iconSource', field(g, 'iconSource', ''), '', []);
  attrs = optAttr(attrs, 'iconRotation', field(g, 'iconRotation', 0), 0, []);
  attrs = optAttr(attrs, 'iconFlip', logical(field(g, 'iconFlip', false)), false, []);
  attrs = optAttr(attrs, 'iconFixedAspectRatio', logical(field(g, 'iconFixedAspectRatio', false)), false, []);
  node = el('ssd', 'ElementGeometry', attrs);
end
%=============================================================================
function node = buildConnectors(list)
  node = [];
  if isempty(list)
    return
  end
  items = cell(1, numel(list));
  for k = 1:numel(list)
    c = list(k);
    attrs = {'name', c.name; 'kind', c.kind; 'id', field(c, 'id', ''); 'description', field(c, 'description', '')};
    children = buildType(field(c, 'type', []), 'ssc');
    clocks = field(c, 'clocks', {});
    for i = 1:numel(clocks)
      children{end + 1} = el('ssd', 'Clock', {'name', clocks{i}}); %#ok<AGROW>
    end
    g = field(c, 'geometry', []);
    if isstruct(g) && ~isempty(g)
      gAttrs = {'x', g.x; 'y', g.y};
      gAttrs = optAttr(gAttrs, 'systemInnerX', field(g, 'systemInnerX', NaN), NaN, []);
      gAttrs = optAttr(gAttrs, 'systemInnerY', field(g, 'systemInnerY', NaN), NaN, []);
      children{end + 1} = el('ssd', 'ConnectorGeometry', gAttrs); %#ok<AGROW>
    end
    n = el('ssd', 'Connector', attrs, children);
    items{k} = merge(n, origNode(c), {'name', 'kind', 'id', 'description'}, ...
      [typeOrder(), {'Dimension', 'Clock', 'ConnectorGeometry', 'Annotations'}]);
  end
  node = el('ssd', 'Connectors', {}, items);
end
%=============================================================================
function order = typeOrder()
  order = ssp_type_names();
end
%=============================================================================
function node = buildConnection(c)
  attrs = cell(0, 2);
  if ~isempty(field(c, 'startElement', ''))
    attrs(end + 1, :) = {'startElement', c.startElement};
  end
  attrs(end + 1, :) = {'startConnector', c.startConnector};
  if ~isempty(field(c, 'endElement', ''))
    attrs(end + 1, :) = {'endElement', c.endElement};
  end
  attrs(end + 1, :) = {'endConnector', c.endConnector};
  orig = origNode(c);
  if ~isempty(field(c, 'startIndices', []))
    attrs(end + 1, :) = {'startIndices', ssp_num2str(c.startIndices)};
  end
  if ~isempty(field(c, 'endIndices', []))
    attrs(end + 1, :) = {'endIndices', ssp_num2str(c.endIndices)};
  end
  attrs = optAttr(attrs, 'suppressUnitConversion', logical(field(c, 'suppressUnitConversion', false)), false, orig);
  attrs = [attrs; {'description', field(c, 'description', ''); 'id', field(c, 'id', '')}];
  children = {};
  children = addIf(children, buildTransformation(field(c, 'transformation', [])));
  px = field(c, 'pointsX', []);
  py = field(c, 'pointsY', []);
  if ~isempty(px)
    children{end + 1} = el('ssd', 'ConnectionGeometry', {'pointsX', ssp_num2str(px); 'pointsY', ssp_num2str(py)});
  end
  node = el('ssd', 'Connection', attrs, children);
  node = merge(node, orig, {'startElement', 'startConnector', 'endElement', 'endConnector', ...
    'startIndices', 'endIndices', 'suppressUnitConversion', 'description', 'id'}, ...
    {'LinearTransformation', 'BooleanMappingTransformation', 'IntegerMappingTransformation', ...
    'EnumerationMappingTransformation', 'ConnectionGeometry', 'Annotations'});
end
%=============================================================================
function node = buildTransformation(tr)
  node = [];
  if ~isstruct(tr) || isempty(tr) || isempty(field(tr, 'kind', ''))
    return
  end
  if strcmp(tr.kind, 'Linear')
    attrs = cell(0, 2);
    attrs = optAttr(attrs, 'factor', field(tr, 'factor', 1), 1, []);
    attrs = optAttr(attrs, 'offset', field(tr, 'offset', 0), 0, []);
    node = el('ssc', 'LinearTransformation', attrs);
    return
  end
  entries = field(tr, 'entries', []);
  list = cell(1, numel(entries));
  for k = 1:numel(entries)
    list{k} = el('ssc', 'MapEntry', {'source', toText(entries(k).source); 'target', toText(entries(k).target)});
  end
  node = el('ssc', [tr.kind, 'MappingTransformation'], {}, list);
end
%=============================================================================
function s = toText(v)
  if ischar(v)
    s = v;
  else
    s = ssp_num2str(v);
  end
end
%=============================================================================
function node = buildBindings(list)
  node = [];
  if isempty(list)
    return
  end
  items = cell(1, numel(list));
  for k = 1:numel(list)
    b = list(k);
    orig = origNode(b);
    attrs = cell(0, 2);
    attrs = optAttr(attrs, 'type', field(b, 'type', 'application/x-ssp-parameter-set'), 'application/x-ssp-parameter-set', orig);
    attrs(end + 1, :) = {'source', field(b, 'source', '')};
    attrs = optAttr(attrs, 'sourceBase', field(b, 'sourceBase', 'SSD'), 'SSD', orig);
    attrs = [attrs; {'prefix', field(b, 'prefix', ''); 'description', field(b, 'description', ''); 'id', field(b, 'id', '')}];
    children = {};
    if isempty(field(b, 'source', '')) && isstruct(field(b, 'values', []))
      pvOrig = [];
      if ~isempty(orig)
        pvOrig = ssp_kid(orig, 'ParameterValues', 'ssd');
      end
      pv = el('ssd', 'ParameterValues', {}, {buildSsv(b.values, '')});
      children{end + 1} = merge(pv, pvOrig, {}, {'ParameterSet'});
    end
    mappingSource = field(b, 'mappingSource', '');
    mapping = field(b, 'mapping', []);
    if ~isempty(mappingSource) || isstruct(mapping)
      pmOrig = [];
      if ~isempty(orig)
        pmOrig = ssp_kid(orig, 'ParameterMapping', 'ssd');
      end
      pmAttrs = cell(0, 2);
      pmAttrs = optAttr(pmAttrs, 'type', field(b, 'mappingType', 'application/x-ssp-parameter-mapping'), ...
        'application/x-ssp-parameter-mapping', pmOrig);
      pmAttrs(end + 1, :) = {'source', mappingSource};
      pmAttrs = optAttr(pmAttrs, 'sourceBase', field(b, 'mappingSourceBase', 'SSD'), 'SSD', pmOrig);
      pmChildren = {};
      if isempty(mappingSource)
        pmChildren = {buildSsm(mapping, '')};
      end
      pm = el('ssd', 'ParameterMapping', pmAttrs, pmChildren);
      children{end + 1} = merge(pm, pmOrig, {'type', 'source', 'sourceBase'}, {'ParameterMapping'});
    end
    n = el('ssd', 'ParameterBinding', attrs, children);
    items{k} = merge(n, orig, {'type', 'source', 'sourceBase', 'prefix', 'description', 'id'}, ...
      {'ParameterValues', 'ParameterMapping', 'MetaData', 'Signature', 'Annotations'});
  end
  node = el('ssd', 'ParameterBindings', {}, items);
end
%=============================================================================
function node = buildDictionaries(list)
  node = [];
  if isempty(list)
    return
  end
  items = cell(1, numel(list));
  for k = 1:numel(list)
    d = list(k);
    orig = origNode(d);
    attrs = {'name', d.name};
    attrs = optAttr(attrs, 'type', field(d, 'type', 'application/x-ssp-signal-dictionary'), ...
      'application/x-ssp-signal-dictionary', orig);
    attrs(end + 1, :) = {'source', field(d, 'source', '')};
    attrs = optAttr(attrs, 'sourceBase', field(d, 'sourceBase', 'SSD'), 'SSD', orig);
    children = {};
    if isempty(field(d, 'source', '')) && isstruct(field(d, 'dictionary', []))
      children{end + 1} = buildSsb(d.dictionary, ''); %#ok<AGROW>
    end
    n = el('ssd', 'SignalDictionary', attrs, children);
    items{k} = merge(n, orig, {'name', 'type', 'source', 'sourceBase'}, {'SignalDictionary', 'Annotations'});
  end
  node = el('ssd', 'SignalDictionaries', {}, items);
end
%=============================================================================
% Types, enumerations and units (common namespace)
%=============================================================================
function nodes = buildType(t, prefix)
  % Type element (in the ssc or ssv namespace) followed by its dimensions.
  nodes = {};
  if ~isstruct(t) || isempty(t) || isempty(field(t, 'name', ''))
    return
  end
  attrs = field(t, 'attributes', cell(0, 2));
  if isempty(attrs)
    attrs = cell(0, 2);
  end
  attrs = setAttr(attrs, 'unit', field(t, 'unit', ''));
  if strcmp(t.name, 'Enumeration')
    attrs = setAttr(attrs, 'name', field(t, 'enumeration', ''));
  end
  if strcmp(t.name, 'Binary') && ~isempty(field(t, 'mimeType', ''))
    attrs = setAttr(attrs, 'mime-type', t.mimeType);
  end
  children = {};
  dims = field(t, 'dimensions', []);
  if strcmp(prefix, 'ssv')
    value = field(t, 'value', []);
    text = field(t, 'text', '');
    attrs = removeAttr(attrs, 'value');
    if any(strcmp(t.name, {'String', 'Enumeration', 'Binary'}))
      if ischar(value)
        value = {value};
      end
      if isempty(value) && ~isempty(text)
        value = {text};
      end
      if numel(value) == 1 && isempty(dims) && isempty(field(t, 'valueTexts', {}))
        attrs(end + 1, :) = {'value', value{1}};
      else
        for k = 1:numel(value)
          children{end + 1} = el('ssv', 'Value', {'value', value{k}}); %#ok<AGROW>
        end
      end
    else
      if isempty(value) && ~isempty(text)
        valueText = text;
      else
        if isempty(dims) && numel(value) > 1
          dims = autoDimensions(value);
        end
        if ~isvector(value)
          value = permute(value, ndims(value):-1:1);
        end
        valueText = ssp_num2str(value);
        if ~isempty(text) && isequal(reparse(text, t.name), reparse(valueText, t.name))
          valueText = text;
        end
      end
      originalTexts = field(t, 'valueTexts', {});
      if ~isempty(originalTexts) || (~isempty(dims) && ~isscalar(value))
        % One ssv:Value element per element (the SSP 2.0 array form, also kept
        % for a scalar written that way).
        parts = strsplit(strtrim(valueText));
        if isequal(strjoin(parts, ' '), strjoin(originalTexts, ' '))
          parts = originalTexts;
        end
        for k = 1:numel(parts)
          children{end + 1} = el('ssv', 'Value', {'value', parts{k}}); %#ok<AGROW>
        end
      else
        attrs(end + 1, :) = {'value', valueText};
      end
    end
  end
  typeNode = ssp_node([prefix, ':', t.name], ssp_ns(prefix), attrs, children);
  % Keep the attributes written empty in the original type element.
  for k = 1:size(attrs, 1)
    if ischar(attrs{k, 2}) && isempty(attrs{k, 2}) && ~strcmp(attrs{k, 1}, 'value')
      typeNode.attributes(end + 1, :) = attrs(k, :);
    end
  end
  nodes{1} = typeNode;
  for k = 1:numel(dims)
    dAttrs = cell(0, 2);
    if ~isempty(dims(k).sizeConnector)
      dAttrs(end + 1, :) = {'sizeConnector', dims(k).sizeConnector}; %#ok<AGROW>
    elseif ~isnan(dims(k).size)
      dAttrs(end + 1, :) = {'size', dims(k).size}; %#ok<AGROW>
    end
    nodes{end + 1} = el('ssc', 'Dimension', dAttrs); %#ok<AGROW>
  end
end
%=============================================================================
function v = reparse(text, typeName)
  if any(strcmp(typeName, {'Int64', 'UInt64'}))
    v = ssp_parse_int64(text, typeName);
  elseif strcmp(typeName, 'Boolean')
    v = strsplit(lower(strtrim(text)));
    v = strcmp(v, 'true') | strcmp(v, '1');
  else
    v = ssp_str2num(text);
  end
end
%=============================================================================
function dims = autoDimensions(value)
  sz = size(value);
  if isvector(value)
    sz = numel(value);
  end
  dims = struct('size', num2cell(sz), 'sizeConnector', '');
end
%=============================================================================
function attrs = setAttr(attrs, name, value)
  idx = find(strcmp(attrs(:, 1), name), 1);
  if isempty(value)
    if ~isempty(idx) && ~isempty(attrs{idx, 2})
      attrs(idx, :) = [];
    end
  elseif isempty(idx)
    attrs(end + 1, :) = {name, value};
  else
    attrs{idx, 2} = value;
  end
end
%=============================================================================
function attrs = removeAttr(attrs, name)
  attrs(strcmp(attrs(:, 1), name), :) = [];
end
%=============================================================================
function node = buildEnumerations(enums, prefix)
  % The Enumerations container is in the namespace of the document root.
  node = [];
  if isempty(enums)
    return
  end
  list = cell(1, numel(enums));
  for k = 1:numel(enums)
    e = enums(k);
    items = cell(1, numel(e.items));
    for i = 1:numel(e.items)
      items{i} = el('ssc', 'Item', {'name', e.items(i).name; 'value', e.items(i).value});
    end
    n = el('ssc', 'Enumeration', {'name', e.name; 'description', field(e, 'description', '')}, items);
    list{k} = merge(n, origNode(e), {'name', 'description'}, {'Item', 'Annotations'});
  end
  node = el(prefix, 'Enumerations', {}, list);
end
%=============================================================================
function node = buildUnits(units, prefix)
  node = [];
  if isempty(units)
    return
  end
  list = cell(1, numel(units));
  exps = {'kg', 'm', 's', 'A', 'K', 'mol', 'cd', 'rad'};
  for k = 1:numel(units)
    u = units(k);
    b = u.baseUnit;
    attrs = cell(0, 2);
    for i = 1:numel(exps)
      attrs = optAttr(attrs, exps{i}, field(b, exps{i}, 0), 0, []);
    end
    attrs = optAttr(attrs, 'factor', field(b, 'factor', 1), 1, []);
    attrs = optAttr(attrs, 'offset', field(b, 'offset', 0), 0, []);
    n = el('ssc', 'Unit', {'name', u.name; 'description', field(u, 'description', '')}, {el('ssc', 'BaseUnit', attrs)});
    list{k} = merge(n, origNode(u), {'name', 'description'}, {'BaseUnit', 'Annotations'});
  end
  node = el(prefix, 'Units', {}, list);
end
%=============================================================================
% Parameter values, mappings and signal dictionaries
%=============================================================================
function root = buildSsv(ps, version)
  if isempty(version)
    version = field(ps, 'version', '');
  end
  attrs = {'version', version; 'name', field(ps, 'name', '')};
  params = field(ps, 'parameters', []);
  list = cell(1, numel(params));
  for k = 1:numel(params)
    p = params(k);
    n = el('ssv', 'Parameter', {'name', p.name; 'description', field(p, 'description', '')}, buildType(p.type, 'ssv'));
    list{k} = merge(n, origNode(p), {'name', 'description'}, [typeOrder(), {'Dimension', 'Annotations'}]);
  end
  children = {el('ssv', 'Parameters', {}, list)};
  children = addIf(children, buildEnumerations(field(ps, 'enumerations', []), 'ssv'));
  children = addIf(children, buildUnits(field(ps, 'units', []), 'ssv'));
  root = el('ssv', 'ParameterSet', attrs, children);
  root = merge(root, origNode(ps), {'version', 'name'}, ...
    {'Parameters', 'Enumerations', 'Units', 'MetaData', 'Signature', 'Annotations'});
end
%=============================================================================
function root = buildSsm(map, version)
  if isempty(version)
    version = field(map, 'version', '');
  end
  entries = field(map, 'entries', []);
  list = cell(1, numel(entries));
  for k = 1:numel(entries)
    e = entries(k);
    orig = origNode(e);
    attrs = {'source', e.source; 'target', e.target};
    attrs = optAttr(attrs, 'suppressUnitConversion', logical(field(e, 'suppressUnitConversion', false)), false, orig);
    children = {};
    children = addIf(children, buildTransformation(field(e, 'transformation', [])));
    n = el('ssm', 'MappingEntry', attrs, children);
    list{k} = merge(n, orig, {'source', 'target', 'suppressUnitConversion'}, ...
      {'LinearTransformation', 'BooleanMappingTransformation', 'IntegerMappingTransformation', ...
      'EnumerationMappingTransformation', 'Annotations'});
  end
  root = el('ssm', 'ParameterMapping', {'version', version}, list);
  root = merge(root, origNode(map), {'version'}, {'MappingEntry', 'MetaData', 'Signature', 'Annotations'});
end
%=============================================================================
function root = buildSsb(dict, version)
  if isempty(version)
    version = field(dict, 'version', '');
  end
  entries = field(dict, 'entries', []);
  list = cell(1, numel(entries));
  for k = 1:numel(entries)
    e = entries(k);
    n = el('ssb', 'DictionaryEntry', {'name', e.name; 'description', field(e, 'description', '')}, buildType(e.type, 'ssc'));
    list{k} = merge(n, origNode(e), {'name', 'description'}, [typeOrder(), {'Dimension', 'Annotations'}]);
  end
  children = list;
  children = addIf(children, buildEnumerations(field(dict, 'enumerations', []), 'ssb'));
  children = addIf(children, buildUnits(field(dict, 'units', []), 'ssb'));
  root = el('ssb', 'SignalDictionary', {'version', version}, children);
  root = merge(root, origNode(dict), {'version'}, ...
    {'DictionaryEntry', 'Enumerations', 'Units', 'MetaData', 'Signature', 'Annotations'});
end
%=============================================================================
%=============================================================================
function f = validField(name)
  % A structure field name for an element name.
  f = regexprep(name, '[^A-Za-z0-9_]', '_');
  if isempty(f) || isempty(regexp(f, '^[A-Za-z]', 'once'))
    f = ['x', f];
  end
end
%=============================================================================
