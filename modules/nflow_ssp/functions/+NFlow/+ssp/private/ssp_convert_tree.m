%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [tree, diags] = ssp_convert_tree(tree, version, mode, label)
  % Convert an SSP document tree to the target version ('1.0' or '2.0').
  %
  % Writing 1.0 maps the 2.0 constructs to their 1.0 equivalents (Float64 and
  % Float32 to Real, the integer types to Integer, structuralParameter to
  % parameter, unspecified to inout, single array values to scalar values).
  % Every change is recorded in an annotation of type org.nelson.nflow on the
  % root element so that writing 2.0 again restores the original content.
  %
  % Constructs without 1.0 equivalent (clocks, arrays, constant and local
  % connectors, components without source, ScheduledExecution, indexed
  % connections, 64-bit values out of the 32-bit range) are errors in
  % 'strict' mode. In 'tolerant' mode they are mapped to the nearest 1.0
  % construct or removed, and recorded in the annotation as well.
  %
  % Writing 2.0 replays the recorded changes in reverse and removes the
  % annotation.
  if nargin < 4
    label = '';
  end
  diags = struct('level', {}, 'code', {}, 'message', {}, 'where', {});
  ctx = struct('mode', mode, 'label', label, 'records', {{}}, 'diags', diags);
  if strcmp(version, '2.0')
    [tree, ctx] = restore(tree, ctx);
    tree = setVersions(tree, '2.0');
  else
    rootSeg = segment(tree, 1);
    [tree, ctx] = downgrade(tree, rootSeg, ctx);
    tree = setVersions(tree, '1.0');
    if ~isempty(ctx.records)
      tree = attachRecords(tree, ctx.records);
    end
  end
  diags = ctx.diags;
end
%=============================================================================
function ns = nfNs()
  ns = 'urn:org.nelson.nflow:ssp';
end
%=============================================================================
function tree = setVersions(tree, version)
  local = ssp_local(tree);
  roots = {'SystemStructureDescription', 'ssd'; 'ParameterSet', 'ssv'; 'ParameterMapping', 'ssm'; ...
    'SignalDictionary', 'ssb'};
  idx = find(strcmp(roots(:, 1), local), 1);
  if ~isempty(idx) && strcmp(tree.ns, ssp_ns(roots{idx, 2}))
    tree = setAttr(tree, 'version', version);
  end
  for k = 1:numel(tree.children)
    c = tree.children{k};
    if c.tag(1) ~= '#' && ~strcmp(ssp_local(c), 'Annotations')
      tree.children{k} = setVersions(c, version);
    end
  end
end
%=============================================================================
function node = setAttr(node, name, value)
  idx = find(strcmp(node.attributes(:, 1), name), 1);
  if isempty(idx)
    if isempty(node.attributes)
      node.attributes = {name, value};
    else
      node.attributes(end + 1, :) = {name, value};
    end
  else
    node.attributes{idx, 2} = value;
  end
end
%=============================================================================
function [node, old] = removeAttr(node, name)
  old = [];
  idx = find(strcmp(node.attributes(:, 1), name), 1);
  if ~isempty(idx)
    old = node.attributes{idx, 2};
    node.attributes(idx, :) = [];
  end
end
%=============================================================================
function s = escapeName(name)
  s = strrep(name, '%', '%25');
  s = strrep(s, '/', '%2F');
  s = strrep(s, '[', '%5B');
  s = strrep(s, ']', '%5D');
end
%=============================================================================
function seg = segment(node, ordinal)
  local = ssp_local(node);
  if ssp_hasattr(node, 'name') && ~strcmp(local, 'Enumeration')
    seg = [local, '[', escapeName(ssp_attr(node, 'name')), ']'];
  else
    seg = sprintf('%s#%d', local, ordinal);
  end
end
%=============================================================================
function segs = childSegments(node)
  % Path segment of every child element (ordinal among same-name siblings).
  segs = cell(1, numel(node.children));
  counts = containers.Map();
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) == '#'
      segs{k} = '';
      continue
    end
    local = ssp_local(c);
    if isKey(counts, local)
      counts(local) = counts(local) + 1;
    else
      counts(local) = 1;
    end
    segs{k} = segment(c, counts(local));
  end
end
%=============================================================================
function ctx = record(ctx, kind, path, attrs, subtree)
  if nargin < 5
    subtree = [];
  end
  r = struct('kind', kind, 'path', path, 'attrs', {attrs}, 'subtree', subtree);
  ctx.records{end + 1} = r;
end
%=============================================================================
function ctx = problem(ctx, code, message, path)
  % A construct with no 1.0 equivalent: an error in strict mode, a warning
  % (the construct is mapped or removed) in tolerant mode.
  if strcmp(ctx.mode, 'strict')
    level = 'error';
  else
    level = 'warning';
  end
  ctx.diags = ssp_diag(ctx.diags, level, code, message, [ctx.label, ':', path]);
end
%=============================================================================
function ctx = info(ctx, code, message, path)
  ctx.diags = ssp_diag(ctx.diags, 'info', code, message, [ctx.label, ':', path]);
end
%=============================================================================
% Downgrade 2.0 -> 1.0
%=============================================================================
function [node, ctx] = downgrade(node, path, ctx)
  local = ssp_local(node);
  % Attributes of the element itself.
  switch local
    case 'Connector'
      kind = ssp_attr(node, 'kind');
      map = {'structuralParameter', 'parameter', false; 'unspecified', 'inout', false; ...
        'constant', 'parameter', true; 'local', 'output', true};
      idx = find(strcmp(map(:, 1), kind), 1);
      if ~isempty(idx)
        if map{idx, 3}
          ctx = problem(ctx, 'unsupportedKind', sprintf('Connector kind ''%s'' does not exist in SSP 1.0.', kind), path);
        else
          ctx = info(ctx, 'mappedKind', sprintf('Connector kind ''%s'' written as ''%s''.', kind, map{idx, 2}), path);
        end
        node = setAttr(node, 'kind', map{idx, 2});
        ctx = record(ctx, 'attribute', path, {'name', 'kind'; 'value', kind});
      end
    case 'Component'
      impl = ssp_attr(node, 'implementation');
      if strcmp(impl, 'ScheduledExecution')
        ctx = problem(ctx, 'unsupportedImplementation', ...
          'Implementation ''ScheduledExecution'' does not exist in SSP 1.0.', path);
        node = setAttr(node, 'implementation', 'any');
        ctx = record(ctx, 'attribute', path, {'name', 'implementation'; 'value', impl});
      end
    case 'ConnectorGeometry'
      for name = {'systemInnerX', 'systemInnerY'}
        [node, old] = removeAttr(node, name{1});
        if ~isempty(old)
          ctx = record(ctx, 'attribute', path, {'name', name{1}; 'value', old});
        end
      end
  end
  % Type element renamed in place (its owner keeps the path).
  [node, ctx] = downgradeType(node, path, ctx);
  % Children: removals first, then recursion with the final paths.
  % Removal records are stored by decreasing index: the restore replays the
  % records in reverse order, so it inserts back by increasing index.
  keep = true(1, numel(node.children));
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) == '#'
      continue
    end
    [remove, ctx] = mustRemove(c, node, path, k, ctx);
    keep(k) = ~remove;
  end
  for k = numel(node.children):-1:1
    if ~keep(k)
      ctx = record(ctx, 'remove', path, {'index', sprintf('%d', k)}, node.children{k});
    end
  end
  node.children = node.children(keep);
  if strcmp(local, 'System')
    [node, ctx] = dropDanglingConnections(node, path, ctx);
  end
  segs = childSegments(node);
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) == '#' || strcmp(ssp_local(c), 'Annotations')
      continue
    end
    [node.children{k}, ctx] = downgrade(c, [path, '/', segs{k}], ctx);
  end
  % Containers left empty by removals are removed as well (most of them
  % need at least one child). The restore inserts them back first.
  containersList = {'Connectors', 'Connections', 'Elements', 'ParameterBindings', 'SignalDictionaries', ...
    'GraphicalElements'};
  keep = true(1, numel(node.children));
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) ~= '#' && any(strcmp(ssp_local(c), containersList)) && isempty(ssp_kids(c, ''))
      keep(k) = false;
    end
  end
  for k = numel(node.children):-1:1
    if ~keep(k)
      ctx = record(ctx, 'remove', path, {'index', sprintf('%d', k)}, node.children{k});
    end
  end
  node.children = node.children(keep);
end
%=============================================================================
function [node, ctx] = downgradeType(owner, path, ctx)
  % Rename a 2.0 type child of owner to its 1.0 equivalent.
  node = owner;
  if ~any(strcmp(ssp_local(owner), {'Connector', 'Parameter', 'DictionaryEntry'}))
    return
  end
  for k = 1:numel(owner.children)
    c = owner.children{k};
    if c.tag(1) == '#' || ~any(strcmp(c.ns, {ssp_ns('ssc'), ssp_ns('ssv')}))
      continue
    end
    local = ssp_local(c);
    prefix = strtok(c.tag, ':');
    if strcmp(prefix, c.tag)
      prefix = '';
    else
      prefix = [prefix, ':'];
    end
    target = '';
    switch local
      case {'Float64', 'Float32'}
        target = 'Real';
      case {'Int8', 'UInt8', 'Int16', 'UInt16', 'Int32'}
        target = 'Integer';
      case {'UInt32', 'Int64', 'UInt64'}
        target = 'Integer';
        text = ssp_attr(c, 'value', '');
        if ~isempty(text)
          v = ssp_parse_int64(text, ternary(strcmp(local, 'UInt64'), 'UInt64', 'Int64'));
          if any(v > 2147483647) || any(v < -2147483648)
            ctx = problem(ctx, 'integerRange', sprintf( ...
              'Value of type %s is out of the 32-bit range of the SSP 1.0 Integer type.', local), path);
            target = 'Real';
          end
        end
      case 'String'
        values = ssp_kids(c, 'Value', 'ssv');
        if numel(values) == 1
          c = setAttr(c, 'value', ssp_attr(values{1}, 'value'));
          c.children = {};
          node.children{k} = c;
          ctx = record(ctx, 'valueElement', path, {'type', local});
        end
      case {'Enumeration', 'Binary'}
        values = ssp_kids(c, 'Value', 'ssv');
        if numel(values) == 1
          c = setAttr(c, 'value', ssp_attr(values{1}, 'value'));
          c.children = {};
          node.children{k} = c;
          ctx = record(ctx, 'valueElement', path, {'type', local});
        end
    end
    if ~isempty(target)
      c.tag = [prefix, target];
      node.children{k} = c;
      ctx = record(ctx, 'rename', path, {'from', local; 'to', target});
      if ~any(strcmp(local, {'Float64', 'Int32'}))
        ctx = info(ctx, 'mappedType', sprintf('Type %s written as %s.', local, target), path);
      end
    end
  end
end
%=============================================================================
function r = ternary(c, a, b)
  if c
    r = a;
  else
    r = b;
  end
end
%=============================================================================
function [remove, ctx] = mustRemove(c, parent, path, index, ctx)
  % Children without SSP 1.0 equivalent. MetaData and Signature move to the
  % annotation in both modes (no information is lost).
  remove = false;
  local = ssp_local(c);
  parentLocal = ssp_local(parent);
  where = sprintf('%s/%s#%d', path, local, index);
  if any(strcmp(local, {'MetaData', 'Signature'})) && strcmp(c.ns, ssp_ns('ssc'))
    ctx = info(ctx, 'movedToAnnotation', sprintf('%s kept in an annotation (SSP 2.0 only).', local), path);
    remove = true;
    return
  end
  if strcmp(local, 'Clock') && strcmp(c.ns, ssp_ns('ssd'))
    ctx = problem(ctx, 'unsupportedClock', 'Clock references do not exist in SSP 1.0.', where);
    remove = ~strcmp(ctx.mode, 'strict');
    return
  end
  if any(strcmp(parentLocal, {'Connectors', 'Parameters'})) || (strcmp(local, 'DictionaryEntry'))
    reason = arrayOrClock(c);
    if ~isempty(reason)
      ctx = problem(ctx, 'unsupportedType', sprintf('%s ''%s'': %s.', local, ssp_attr(c, 'name'), reason), path);
      remove = ~strcmp(ctx.mode, 'strict');
    end
    return
  end
  if strcmp(parentLocal, 'Elements') && strcmp(local, 'Component') && isempty(ssp_attr(c, 'source'))
    ctx = problem(ctx, 'missingSource', sprintf('Component ''%s'' has no source (required in SSP 1.0).', ...
      ssp_attr(c, 'name')), path);
    remove = ~strcmp(ctx.mode, 'strict');
    return
  end
  if strcmp(parentLocal, 'Connections') && (ssp_hasattr(c, 'startIndices') || ssp_hasattr(c, 'endIndices'))
    ctx = problem(ctx, 'indexedConnection', sprintf('Connection %s.%s -> %s.%s uses array indices.', ...
      ssp_attr(c, 'startElement'), ssp_attr(c, 'startConnector'), ssp_attr(c, 'endElement'), ...
      ssp_attr(c, 'endConnector')), path);
    remove = ~strcmp(ctx.mode, 'strict');
  end
end
%=============================================================================
function reason = arrayOrClock(c)
  reason = '';
  if ~isempty(ssp_kids(c, 'Dimension', 'ssc'))
    reason = 'arrays do not exist in SSP 1.0';
    return
  end
  for k = 1:numel(c.children)
    t = c.children{k};
    if t.tag(1) == '#'
      continue
    end
    if strcmp(ssp_local(t), 'Clock') && strcmp(t.ns, ssp_ns('ssc'))
      reason = 'the Clock type does not exist in SSP 1.0';
      return
    end
    if numel(ssp_kids(t, 'Value', 'ssv')) > 1
      reason = 'arrays do not exist in SSP 1.0';
      return
    end
  end
end
%=============================================================================
function [sys, ctx] = dropDanglingConnections(sys, path, ctx)
  % Remove the connections whose ends were removed (tolerant mode).
  % Connectors and elements removed deeper in the walk are excluded here.
  if strcmp(ctx.mode, 'strict')
    return
  end
  connectors = containers.Map();
  hasConnectors = containers.Map();
  % The connectors of the system itself (a connection end without element)
  % live under the empty key.
  connectors('') = keptConnectors(ssp_kid(sys, 'Connectors', 'ssd'));
  hasConnectors('') = true;
  elements = ssp_kid(sys, 'Elements', 'ssd');
  list = {};
  if ~isempty(elements)
    list = elements.children;
  end
  for k = 1:numel(list)
    e = list{k};
    if e.tag(1) == '#'
      continue
    end
    if strcmp(ssp_local(e), 'Component') && isempty(ssp_attr(e, 'source'))
      continue
    end
    name = ssp_attr(e, 'name');
    cn = ssp_kid(e, 'Connectors', 'ssd');
    connectors(name) = keptConnectors(cn);
    hasConnectors(name) = ~isempty(cn) || strcmp(ssp_local(e), 'System');
  end
  ci = 0;
  for k = 1:numel(sys.children)
    if sys.children{k}.tag(1) ~= '#' && strcmp(ssp_local(sys.children{k}), 'Connections')
      ci = k;
    end
  end
  if ci == 0
    return
  end
  conns = sys.children{ci};
  keep = true(1, numel(conns.children));
  for k = numel(conns.children):-1:1
    c = conns.children{k};
    if c.tag(1) == '#'
      continue
    end
    ok = endpointExists(connectors, hasConnectors, ssp_attr(c, 'startElement'), ssp_attr(c, 'startConnector')) && ...
      endpointExists(connectors, hasConnectors, ssp_attr(c, 'endElement'), ssp_attr(c, 'endConnector'));
    if ~ok
      keep(k) = false;
      ctx = record(ctx, 'remove', [path, '/Connections#1'], {'index', sprintf('%d', k)}, c);
      ctx = problem(ctx, 'danglingConnection', sprintf('Connection %s.%s -> %s.%s removed with its end.', ...
        ssp_attr(c, 'startElement'), ssp_attr(c, 'startConnector'), ssp_attr(c, 'endElement'), ...
        ssp_attr(c, 'endConnector')), path);
    end
  end
  conns.children = conns.children(keep);
  sys.children{ci} = conns;
end
%=============================================================================
function names = keptConnectors(cn)
  names = {};
  list = ssp_kids(cn, 'Connector', 'ssd');
  for k = 1:numel(list)
    if isempty(arrayOrClock(list{k}))
      names{end + 1} = ssp_attr(list{k}, 'name'); %#ok<AGROW>
    end
  end
end
%=============================================================================
function ok = endpointExists(connectors, hasConnectors, element, connector)
  key = element;
  if isempty(key)
    key = '';
  end
  if ~isKey(connectors, key)
    ok = false;
    return
  end
  if ~isempty(element) && ~hasConnectors(key)
    ok = true;
    return
  end
  ok = any(strcmp(connectors(key), connector));
end
%=============================================================================
function tree = attachRecords(tree, records)
  items = cell(1, numel(records));
  for k = 1:numel(records)
    r = records{k};
    attrs = [{'path', r.path}; r.attrs];
    children = {};
    if ~isempty(r.subtree)
      children = {r.subtree};
    end
    items{k} = ssp_node(['nf:', r.kind], nfNs(), attrs, children);
  end
  downgradeNode = ssp_node('nf:Downgrade', nfNs(), {'from', '2.0'; 'to', '1.0'}, items);
  downgradeNode.nsdecl = {'nf', nfNs()};
  annotation = ssp_node('ssc:Annotation', ssp_ns('ssc'), {'type', 'org.nelson.nflow'}, {downgradeNode});
  idx = 0;
  for k = 1:numel(tree.children)
    c = tree.children{k};
    if c.tag(1) ~= '#' && strcmp(ssp_local(c), 'Annotations')
      idx = k;
    end
  end
  if idx == 0
    % The Annotations element of a root is in the namespace of that root.
    prefix = strtok(tree.tag, ':');
    if strcmp(prefix, tree.tag)
      tag = 'Annotations';
    else
      tag = [prefix, ':Annotations'];
    end
    tree.children{end + 1} = ssp_node(tag, tree.ns, {}, {annotation});
  else
    a = tree.children{idx};
    a.children = [a.children(cellfun(@(x) ~isDowngradeAnnotation(x), a.children)), {annotation}];
    tree.children{idx} = a;
  end
end
%=============================================================================
function tf = isDowngradeAnnotation(a)
  tf = a.tag(1) ~= '#' && strcmp(ssp_local(a), 'Annotation') && strcmp(ssp_attr(a, 'type'), 'org.nelson.nflow') ...
    && ~isempty(ssp_kids_ns(a, 'Downgrade'));
end
%=============================================================================
function kids = ssp_kids_ns(node, local)
  kids = {};
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) ~= '#' && strcmp(c.ns, nfNs()) && strcmp(ssp_local(c), local)
      kids{end + 1} = c; %#ok<AGROW>
    end
  end
end
%=============================================================================
% Restore 1.0 -> 2.0
%=============================================================================
function [tree, ctx] = restore(tree, ctx)
  ai = 0;
  for k = 1:numel(tree.children)
    c = tree.children{k};
    if c.tag(1) ~= '#' && strcmp(ssp_local(c), 'Annotations')
      ai = k;
    end
  end
  if ai == 0
    return
  end
  annotations = tree.children{ai};
  di = find(cellfun(@(x) isDowngradeAnnotation(x), annotations.children), 1);
  if isempty(di)
    return
  end
  down = ssp_kids_ns(annotations.children{di}, 'Downgrade');
  records = down{1}.children;
  annotations.children(di) = [];
  if isempty(annotations.children)
    tree.children(ai) = [];
  else
    tree.children{ai} = annotations;
  end
  rootSeg = segment(tree, 1);
  % Replay in reverse order: insertions at recorded indices then renames.
  for k = numel(records):-1:1
    r = records{k};
    if r.tag(1) == '#'
      continue
    end
    path = ssp_attr(r, 'path');
    [tree, found] = applyAt(tree, splitPath(path), rootSeg, r);
    if ~found
      ctx.diags = ssp_diag(ctx.diags, 'warning', 'restoreFailed', ...
        sprintf('Cannot restore the SSP 2.0 content recorded for %s (the model changed).', path), ctx.label);
    end
  end
  if ~isempty(records)
    ctx.diags = ssp_diag(ctx.diags, 'info', 'restored', 'SSP 2.0 content recorded by an earlier 1.0 export restored.', ctx.label);
  end
end
%=============================================================================
function segs = splitPath(path)
  segs = strsplit(path, '/');
end
%=============================================================================
function [node, found] = applyAt(node, segs, rootSeg, r)
  found = false;
  if isempty(segs) || ~strcmp(segs{1}, rootSeg)
    return
  end
  if numel(segs) == 1
    [node, found] = applyRecord(node, r);
    return
  end
  childSegs = childSegments(node);
  idx = find(strcmp(childSegs, segs{2}), 1);
  if isempty(idx)
    return
  end
  [node.children{idx}, found] = applyAt(node.children{idx}, segs(2:end), segs{2}, r);
end
%=============================================================================
function [node, found] = applyRecord(node, r)
  found = true;
  switch ssp_local(r)
    case 'attribute'
      node = setAttr(node, ssp_attr(r, 'name'), ssp_attr(r, 'value'));
    case 'rename'
      from = ssp_attr(r, 'from');
      to = ssp_attr(r, 'to');
      found = false;
      for k = 1:numel(node.children)
        c = node.children{k};
        if c.tag(1) ~= '#' && strcmp(ssp_local(c), to) && any(strcmp(c.ns, {ssp_ns('ssc'), ssp_ns('ssv')}))
          prefix = strtok(c.tag, ':');
          if strcmp(prefix, c.tag)
            c.tag = from;
          else
            c.tag = [prefix, ':', from];
          end
          node.children{k} = c;
          found = true;
          break
        end
      end
    case 'valueElement'
      found = false;
      for k = 1:numel(node.children)
        c = node.children{k};
        if c.tag(1) ~= '#' && strcmp(ssp_local(c), ssp_attr(r, 'type')) && strcmp(c.ns, ssp_ns('ssv'))
          [c, value] = removeAttr(c, 'value');
          prefix = strtok(c.tag, ':');
          if strcmp(prefix, c.tag)
            tag = 'Value';
          else
            tag = [prefix, ':Value'];
          end
          c.children = {ssp_node(tag, ssp_ns('ssv'), {'value', value}, {})};
          node.children{k} = c;
          found = true;
          break
        end
      end
    case 'remove'
      index = str2double(ssp_attr(r, 'index'));
      subtree = [];
      for k = 1:numel(r.children)
        if r.children{k}.tag(1) ~= '#'
          subtree = r.children{k};
        end
      end
      if isempty(subtree)
        found = false;
        return
      end
      n = numel(node.children);
      index = max(1, min(index, n + 1));
      node.children = [node.children(1:index - 1), {subtree}, node.children(index:end)];
    otherwise
      found = false;
  end
end
%=============================================================================
