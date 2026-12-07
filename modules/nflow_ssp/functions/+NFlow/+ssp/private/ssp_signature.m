%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sig = ssp_signature(doc)
  % Canonical text of what an import reads from a system structure: systems,
  % connectors, elements, connections with their transformations, parameter
  % values and the default experiment. Two descriptions with the same
  % signature import to the same model; the order of declarations and the
  % presentation (geometry, annotations) do not count.
  sig = systemSignature(doc.system);
  de = doc.defaultExperiment;
  if de.present
    sig = sprintf('%s|X:%s,%s', sig, ssp_num2str(de.startTime), ssp_num2str(de.stopTime));
  end
end
%=============================================================================
function s = systemSignature(sys)
  if isempty(sys)
    s = '';
    return
  end
  parts = {['S:', sys.name], ['C:', connectorsSignature(sys.connectors)], ...
    ['P:', bindingsSignature(sys.parameterBindings)]};
  elems = cell(1, numel(sys.elements));
  for k = 1:numel(sys.elements)
    e = sys.elements(k);
    switch e.kind
      case 'System'
        body = systemSignature(e.system);
      case 'Component'
        body = sprintf('%s,%s,%s,C:%s,P:%s', e.type, e.source, e.implementation, ...
          connectorsSignature(e.connectors), bindingsSignature(e.parameterBindings));
        if isstruct(e.document) && ~isempty(e.document)
          body = [body, ',D:', systemSignature(e.document.system)];
        end
      otherwise
        body = connectorsSignature(e.connectors);
    end
    elems{k} = sprintf('%s/%s{%s}', e.name, e.kind, body);
  end
  parts{end + 1} = ['E:', sortedJoin(elems, ';')];
  conns = cell(1, numel(sys.connections));
  for k = 1:numel(sys.connections)
    c = sys.connections(k);
    conns{k} = sprintf('%s.%s>%s.%s%s', c.startElement, c.startConnector, c.endElement, ...
      c.endConnector, transformationSignature(c.transformation));
  end
  parts{end + 1} = ['L:', sortedJoin(conns, ';')];
  s = ['(', strjoin(parts, '|'), ')'];
end
%=============================================================================
function s = connectorsSignature(connectors)
  items = cell(1, numel(connectors));
  for k = 1:numel(connectors)
    c = connectors(k);
    items{k} = sprintf('%s/%s/%s/%s', c.name, c.kind, c.type.name, c.type.unit);
  end
  s = sortedJoin(items, ';');
end
%=============================================================================
function s = bindingsSignature(bindings)
  items = cell(1, numel(bindings));
  for k = 1:numel(bindings)
    b = bindings(k);
    values = {};
    if isstruct(b.values) && ~isempty(b.values)
      for i = 1:numel(b.values.parameters)
        p = b.values.parameters(i);
        values{end + 1} = sprintf('%s=%s', p.name, p.type.text); %#ok<AGROW>
      end
    end
    mapping = '';
    if isstruct(b.mapping) && ~isempty(b.mapping)
      entries = cell(1, numel(b.mapping.entries));
      for i = 1:numel(b.mapping.entries)
        entries{i} = sprintf('%s>%s', b.mapping.entries(i).source, b.mapping.entries(i).target);
      end
      mapping = sortedJoin(entries, ',');
    end
    items{k} = sprintf('%s[%s][%s]', b.prefix, sortedJoin(values, ','), mapping);
  end
  s = joinItems(items, ';');
end
%=============================================================================
function s = transformationSignature(tr)
  s = '';
  if isempty(tr) || ~isstruct(tr) || isempty(tr.kind)
    return
  end
  if strcmp(tr.kind, 'Linear')
    s = sprintf('[L%s,%s]', ssp_num2str(tr.factor), ssp_num2str(tr.offset));
  else
    entries = cell(1, numel(tr.entries));
    for k = 1:numel(tr.entries)
      entries{k} = sprintf('%s>%s', tr.entries(k).source, tr.entries(k).target);
    end
    s = sprintf('[%s:%s]', tr.kind, sortedJoin(entries, ','));
  end
end
%=============================================================================
function s = sortedJoin(items, sep)
  if isempty(items)
    s = '';
  else
    s = strjoin(sort(items), sep);
  end
end
%=============================================================================
function s = joinItems(items, sep)
  if isempty(items)
    s = '';
  else
    s = strjoin(items, sep);
  end
end
%=============================================================================
