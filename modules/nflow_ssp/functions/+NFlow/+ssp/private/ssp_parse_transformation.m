%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tr = ssp_parse_transformation(owner)
  % Transformation child (ssc namespace) of a connection or mapping entry.
  %   tr.kind    'Linear', 'Boolean', 'Integer', 'Enumeration' or '' (none)
  %   tr.factor, tr.offset (Linear)
  %   tr.entries struct array {source, target} as text (mappings)
  tr = struct('kind', '', 'factor', 1, 'offset', 0, 'entries', struct('source', {}, 'target', {}));
  if isempty(owner)
    return
  end
  map = {'LinearTransformation', 'Linear'; 'BooleanMappingTransformation', 'Boolean'; ...
    'IntegerMappingTransformation', 'Integer'; 'EnumerationMappingTransformation', 'Enumeration'};
  for k = 1:size(map, 1)
    node = ssp_kid(owner, map{k, 1}, 'ssc');
    if isempty(node)
      continue
    end
    tr.kind = map{k, 2};
    if strcmp(tr.kind, 'Linear')
      tr.factor = str2double(ssp_attr(node, 'factor', '1'));
      tr.offset = str2double(ssp_attr(node, 'offset', '0'));
    else
      entries = ssp_kids(node, 'MapEntry', 'ssc');
      for i = 1:numel(entries)
        tr.entries(end + 1) = struct('source', ssp_attr(entries{i}, 'source'), ...
          'target', ssp_attr(entries{i}, 'target'));
      end
    end
    return
  end
end
%=============================================================================
