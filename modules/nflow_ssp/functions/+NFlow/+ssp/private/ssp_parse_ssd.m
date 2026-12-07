%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function doc = ssp_parse_ssd(root, path)
  % System structure description (ssd:SystemStructureDescription element).
  %   doc.version            '1.0' or '2.0' (schema family, '' if unknown)
  %   doc.versionAttribute   version attribute as written (e.g. '2.0.1')
  %   doc.name, doc.id, doc.description
  %   doc.attributes         every root attribute (N-by-2 cell)
  %   doc.system             root system (see ssp_parse_ssd>parseSystem)
  %   doc.enumerations, doc.units
  %   doc.defaultExperiment  struct {present, startTime, stopTime}
  %   doc.path               file the document was read from
  %   doc.node               XML tree (kept for lossless rewriting)
  if nargin < 2
    path = '';
  end
  doc = struct();
  doc.versionAttribute = ssp_attr(root, 'version');
  doc.version = ssp_schema_version(doc.versionAttribute);
  doc.name = ssp_attr(root, 'name');
  doc.id = ssp_attr(root, 'id');
  doc.description = ssp_attr(root, 'description');
  doc.attributes = root.attributes;
  doc.system = parseSystem(ssp_kid(root, 'System', 'ssd'));
  doc.enumerations = ssp_parse_enums(root);
  doc.units = ssp_parse_units(root);
  de = ssp_kid(root, 'DefaultExperiment', 'ssd');
  doc.defaultExperiment = struct('present', ~isempty(de), ...
    'startTime', str2double(ssp_attr(de, 'startTime', 'NaN')), ...
    'stopTime', str2double(ssp_attr(de, 'stopTime', 'NaN')), 'node', de);
  doc.path = path;
  doc.node = root;
end
%=============================================================================
function sys = parseSystem(node)
  % sys.name, .id, .description, .connectors, .elements, .connections,
  % .parameterBindings, .signalDictionaries, .geometry (SystemGeometry),
  % .elementGeometry, .notes, .node
  sys = struct('name', ssp_attr(node, 'name'), 'id', ssp_attr(node, 'id'), ...
    'description', ssp_attr(node, 'description'), ...
    'connectors', parseConnectors(node), 'elements', emptyElements(), ...
    'connections', emptyConnections(), 'parameterBindings', parseBindings(node), ...
    'signalDictionaries', parseDictionaries(node), 'geometry', [], ...
    'elementGeometry', parseElementGeometry(node), ...
    'notes', struct('x1', {}, 'y1', {}, 'x2', {}, 'y2', {}, 'text', {}, 'node', {}), 'node', node);
  if isempty(node)
    return
  end
  elementsNode = ssp_kid(node, 'Elements', 'ssd');
  list = ssp_kids(elementsNode, '', 'ssd');
  for k = 1:numel(list)
    sys.elements(end + 1) = parseElement(list{k});
  end
  connectionsNode = ssp_kid(node, 'Connections', 'ssd');
  list = ssp_kids(connectionsNode, 'Connection', 'ssd');
  for k = 1:numel(list)
    sys.connections(end + 1) = parseConnection(list{k});
  end
  g = ssp_kid(node, 'SystemGeometry', 'ssd');
  if ~isempty(g)
    sys.geometry = struct('x1', str2double(ssp_attr(g, 'x1', '0')), 'y1', str2double(ssp_attr(g, 'y1', '0')), ...
      'x2', str2double(ssp_attr(g, 'x2', '0')), 'y2', str2double(ssp_attr(g, 'y2', '0')));
  end
  ge = ssp_kid(node, 'GraphicalElements', 'ssd');
  notes = ssp_kids(ge, 'Note', 'ssd');
  for k = 1:numel(notes)
    n = notes{k};
    sys.notes(end + 1) = struct('x1', str2double(ssp_attr(n, 'x1', '0')), ...
      'y1', str2double(ssp_attr(n, 'y1', '0')), 'x2', str2double(ssp_attr(n, 'x2', '0')), ...
      'y2', str2double(ssp_attr(n, 'y2', '0')), 'text', ssp_attr(n, 'text'), 'node', n);
  end
end
%=============================================================================
function e = emptyElements()
  e = struct('kind', {}, 'name', {}, 'id', {}, 'description', {}, 'source', {}, 'type', {}, ...
    'implementation', {}, 'dictionary', {}, 'connectors', {}, 'parameterBindings', {}, ...
    'geometry', {}, 'system', {}, 'document', {}, 'node', {});
end
%=============================================================================
function c = emptyConnections()
  c = struct('startElement', {}, 'startConnector', {}, 'startIndices', {}, 'endElement', {}, ...
    'endConnector', {}, 'endIndices', {}, 'suppressUnitConversion', {}, 'description', {}, ...
    'id', {}, 'transformation', {}, 'pointsX', {}, 'pointsY', {}, 'node', {});
end
%=============================================================================
function e = parseElement(node)
  kind = ssp_local(node);
  e = struct('kind', kind, 'name', ssp_attr(node, 'name'), 'id', ssp_attr(node, 'id'), ...
    'description', ssp_attr(node, 'description'), 'source', ssp_attr(node, 'source'), ...
    'type', '', 'implementation', '', 'dictionary', '', 'connectors', parseConnectors(node), ...
    'parameterBindings', parseBindings(node), 'geometry', parseElementGeometry(node), ...
    'system', [], 'document', [], 'node', node);
  switch kind
    case 'Component'
      if ssp_hasattr(node, 'source')
        e.type = ssp_attr(node, 'type', 'application/x-fmu-sharedlibrary');
      else
        e.type = ssp_attr(node, 'type', '');
      end
      e.implementation = ssp_attr(node, 'implementation', 'any');
    case 'SignalDictionaryReference'
      e.dictionary = ssp_attr(node, 'dictionary');
    case 'System'
      e.system = parseSystem(node);
  end
end
%=============================================================================
function list = parseConnectors(node)
  list = struct('name', {}, 'kind', {}, 'id', {}, 'description', {}, 'type', {}, ...
    'clocks', {}, 'geometry', {}, 'node', {});
  connectorsNode = ssp_kid(node, 'Connectors', 'ssd');
  items = ssp_kids(connectorsNode, 'Connector', 'ssd');
  for k = 1:numel(items)
    c = items{k};
    clocks = {};
    clockRefs = ssp_kids(c, 'Clock', 'ssd');
    for i = 1:numel(clockRefs)
      clocks{end + 1} = ssp_attr(clockRefs{i}, 'name'); %#ok<AGROW>
    end
    g = ssp_kid(c, 'ConnectorGeometry', 'ssd');
    geom = [];
    if ~isempty(g)
      geom = struct('x', str2double(ssp_attr(g, 'x', '0')), 'y', str2double(ssp_attr(g, 'y', '0')), ...
        'systemInnerX', str2double(ssp_attr(g, 'systemInnerX', 'NaN')), ...
        'systemInnerY', str2double(ssp_attr(g, 'systemInnerY', 'NaN')));
    end
    list(end + 1) = struct('name', ssp_attr(c, 'name'), 'kind', ssp_attr(c, 'kind'), ...
      'id', ssp_attr(c, 'id'), 'description', ssp_attr(c, 'description'), ...
      'type', ssp_parse_type(c, 'ssc'), 'clocks', {clocks}, 'geometry', geom, 'node', c); %#ok<AGROW>
  end
end
%=============================================================================
function geom = parseElementGeometry(node)
  geom = [];
  g = ssp_kid(node, 'ElementGeometry', 'ssd');
  if isempty(g)
    return
  end
  geom = struct('x1', str2double(ssp_attr(g, 'x1', '0')), 'y1', str2double(ssp_attr(g, 'y1', '0')), ...
    'x2', str2double(ssp_attr(g, 'x2', '0')), 'y2', str2double(ssp_attr(g, 'y2', '0')), ...
    'rotation', str2double(ssp_attr(g, 'rotation', '0')), 'iconSource', ssp_attr(g, 'iconSource'), ...
    'iconRotation', str2double(ssp_attr(g, 'iconRotation', '0')), ...
    'iconFlip', strcmpi(ssp_attr(g, 'iconFlip', 'false'), 'true'), ...
    'iconFixedAspectRatio', strcmpi(ssp_attr(g, 'iconFixedAspectRatio', 'false'), 'true'));
end
%=============================================================================
function c = parseConnection(node)
  g = ssp_kid(node, 'ConnectionGeometry', 'ssd');
  c = struct('startElement', ssp_attr(node, 'startElement'), ...
    'startConnector', ssp_attr(node, 'startConnector'), ...
    'startIndices', ssp_str2num(ssp_attr(node, 'startIndices')), ...
    'endElement', ssp_attr(node, 'endElement'), 'endConnector', ssp_attr(node, 'endConnector'), ...
    'endIndices', ssp_str2num(ssp_attr(node, 'endIndices')), ...
    'suppressUnitConversion', strcmpi(ssp_attr(node, 'suppressUnitConversion', 'false'), 'true'), ...
    'description', ssp_attr(node, 'description'), 'id', ssp_attr(node, 'id'), ...
    'transformation', ssp_parse_transformation(node), ...
    'pointsX', ssp_str2num(ssp_attr(g, 'pointsX')), 'pointsY', ssp_str2num(ssp_attr(g, 'pointsY')), ...
    'node', node);
end
%=============================================================================
function list = parseBindings(node)
  list = struct('type', {}, 'source', {}, 'sourceBase', {}, 'prefix', {}, 'description', {}, ...
    'id', {}, 'values', {}, 'mappingSource', {}, 'mappingSourceBase', {}, 'mappingType', {}, ...
    'mapping', {}, 'node', {});
  bindingsNode = ssp_kid(node, 'ParameterBindings', 'ssd');
  items = ssp_kids(bindingsNode, 'ParameterBinding', 'ssd');
  for k = 1:numel(items)
    b = items{k};
    values = [];
    pvNode = ssp_kid(b, 'ParameterValues', 'ssd');
    psNode = ssp_kid(pvNode, 'ParameterSet', 'ssv');
    if ~isempty(psNode)
      values = ssp_parse_ssv(psNode);
    end
    mapping = [];
    pmNode = ssp_kid(b, 'ParameterMapping', 'ssd');
    inlineMap = ssp_kid(pmNode, 'ParameterMapping', 'ssm');
    if ~isempty(inlineMap)
      mapping = ssp_parse_ssm(inlineMap);
    end
    list(end + 1) = struct('type', ssp_attr(b, 'type', 'application/x-ssp-parameter-set'), ...
      'source', ssp_attr(b, 'source'), 'sourceBase', ssp_attr(b, 'sourceBase', 'SSD'), ...
      'prefix', ssp_attr(b, 'prefix'), 'description', ssp_attr(b, 'description'), ...
      'id', ssp_attr(b, 'id'), 'values', values, ...
      'mappingSource', ssp_attr(pmNode, 'source'), ...
      'mappingSourceBase', ssp_attr(pmNode, 'sourceBase', 'SSD'), ...
      'mappingType', ssp_attr(pmNode, 'type', 'application/x-ssp-parameter-mapping'), ...
      'mapping', mapping, 'node', b); %#ok<AGROW>
  end
end
%=============================================================================
function list = parseDictionaries(node)
  list = struct('name', {}, 'source', {}, 'sourceBase', {}, 'type', {}, 'dictionary', {}, 'node', {});
  dictsNode = ssp_kid(node, 'SignalDictionaries', 'ssd');
  items = ssp_kids(dictsNode, 'SignalDictionary', 'ssd');
  for k = 1:numel(items)
    d = items{k};
    inline = ssp_kid(d, 'SignalDictionary', 'ssb');
    dict = [];
    if ~isempty(inline)
      dict = ssp_parse_ssb(inline);
    end
    list(end + 1) = struct('name', ssp_attr(d, 'name'), 'source', ssp_attr(d, 'source'), ...
      'sourceBase', ssp_attr(d, 'sourceBase', 'SSD'), ...
      'type', ssp_attr(d, 'type', 'application/x-ssp-signal-dictionary'), ...
      'dictionary', dict, 'node', d); %#ok<AGROW>
  end
end
%=============================================================================
