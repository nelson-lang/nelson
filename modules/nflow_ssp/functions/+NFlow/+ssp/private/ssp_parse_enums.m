%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function enums = ssp_parse_enums(owner)
  % Enumerations declared under an ssc:Enumerations child of owner.
  %   enums(k).name, .description, .items (struct array {name, value}), .node
  enums = struct('name', {}, 'description', {}, 'items', {}, 'node', {});
  enumsNode = ssp_kid(owner, 'Enumerations');
  if isempty(enumsNode)
    return
  end
  list = ssp_kids(enumsNode, 'Enumeration', 'ssc');
  for k = 1:numel(list)
    e = list{k};
    items = struct('name', {}, 'value', {});
    itemNodes = ssp_kids(e, 'Item', 'ssc');
    for i = 1:numel(itemNodes)
      items(end + 1) = struct('name', ssp_attr(itemNodes{i}, 'name'), ...
        'value', str2double(ssp_attr(itemNodes{i}, 'value', 'NaN'))); %#ok<AGROW>
    end
    enums(end + 1) = struct('name', ssp_attr(e, 'name'), 'description', ssp_attr(e, 'description'), ...
      'items', items, 'node', e); %#ok<AGROW>
  end
end
%=============================================================================
