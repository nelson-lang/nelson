%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function t = ssp_parse_type(owner, typeNs)
  % Type of a connector (typeNs = 'ssc') or of a parameter (typeNs = 'ssv').
  %   t.name        'Real', 'Float64', ..., 'Clock' or '' (unspecified)
  %   t.unit        unit name (floating point types)
  %   t.enumeration enumeration type name (Enumeration)
  %   t.mimeType    MIME type (Binary)
  %   t.attributes  every attribute of the type element (N-by-2 cell)
  %   t.dimensions  struct array {size, sizeConnector} (empty for a scalar)
  %   t.value       parsed value (parameters only): double row vector, int64 /
  %                 uint64 for the 64-bit types, logical, or cell of char
  %   t.text        value as written (parameters only)
  %   t.valueTexts  SSP 2.0 ssv:Value elements as written (cell, parameters
  %                 only); empty when the value is a 'value' attribute
  t = struct('name', '', 'unit', '', 'enumeration', '', 'mimeType', '', ...
    'attributes', {cell(0, 2)}, 'dimensions', struct('size', {}, 'sizeConnector', {}), ...
    'value', [], 'text', '', 'valueTexts', {{}});
  if isempty(owner)
    return
  end
  names = ssp_type_names();
  typeNode = [];
  for k = 1:numel(owner.children)
    c = owner.children{k};
    if c.tag(1) == '#'
      continue
    end
    if strcmp(c.ns, ssp_ns(typeNs)) && any(strcmp(ssp_local(c), names))
      typeNode = c;
      break
    end
  end
  % Dimensions are children of the owner in the common namespace.
  dims = ssp_kids(owner, 'Dimension', 'ssc');
  for k = 1:numel(dims)
    sz = ssp_attr(dims{k}, 'size', '');
    if isempty(sz)
      szv = NaN;
    else
      szv = str2double(sz);
    end
    t.dimensions(end + 1) = struct('size', szv, 'sizeConnector', ssp_attr(dims{k}, 'sizeConnector', ''));
  end
  if isempty(typeNode)
    return
  end
  t.name = ssp_local(typeNode);
  t.attributes = typeNode.attributes;
  t.unit = ssp_attr(typeNode, 'unit', '');
  if strcmp(t.name, 'Enumeration')
    t.enumeration = ssp_attr(typeNode, 'name', '');
  end
  if strcmp(t.name, 'Binary')
    t.mimeType = ssp_attr(typeNode, 'mime-type', 'application/octet-stream');
  end
  if ~strcmp(typeNs, 'ssv')
    return
  end
  % Parameter value.
  [~, ~, numeric, integer] = ssp_type_names();
  valueKids = ssp_kids(typeNode, 'Value', 'ssv');
  if any(strcmp(t.name, {'String', 'Enumeration', 'Binary'}))
    if ~isempty(valueKids)
      vals = cell(1, numel(valueKids));
      for k = 1:numel(valueKids)
        vals{k} = ssp_attr(valueKids{k}, 'value', '');
      end
      t.value = vals;
      t.text = strjoin(vals, ' ');
      t.valueTexts = vals;
    else
      t.text = ssp_attr(typeNode, 'value', '');
      t.value = {t.text};
    end
    return
  end
  if ~isempty(valueKids)
    % SSP 2.0: one ssv:Value element per array element.
    t.valueTexts = cell(1, numel(valueKids));
    for k = 1:numel(valueKids)
      t.valueTexts{k} = strtrim(ssp_attr(valueKids{k}, 'value', ''));
    end
    t.text = strjoin(t.valueTexts, ' ');
  else
    t.text = ssp_attr(typeNode, 'value', '');
  end
  if strcmp(t.name, 'Boolean')
    parts = strsplit(strtrim(t.text));
    t.value = false(1, numel(parts));
    for k = 1:numel(parts)
      t.value(k) = any(strcmpi(parts{k}, {'true', '1'}));
    end
  elseif any(strcmp(t.name, {'Int64', 'UInt64'}))
    t.value = ssp_parse_int64(t.text, t.name);
  elseif any(strcmp(t.name, [numeric, integer]))
    t.value = ssp_str2num(t.text);
  end
end
%=============================================================================
