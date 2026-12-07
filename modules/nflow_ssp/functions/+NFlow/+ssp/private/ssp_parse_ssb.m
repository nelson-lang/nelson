%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function dict = ssp_parse_ssb(root)
  % Signal dictionary (ssb:SignalDictionary element, inline or from a .ssb).
  %   dict.version, dict.entries (struct array {name, description, type}),
  %   dict.enumerations, dict.units, dict.node
  dict = struct('version', ssp_attr(root, 'version'), ...
    'entries', struct('name', {}, 'description', {}, 'type', {}, 'node', {}), ...
    'enumerations', ssp_parse_enums(root), 'units', ssp_parse_units(root), 'node', root);
  list = ssp_kids(root, 'DictionaryEntry', 'ssb');
  for k = 1:numel(list)
    e = list{k};
    dict.entries(end + 1) = struct('name', ssp_attr(e, 'name'), 'description', ssp_attr(e, 'description'), ...
      'type', ssp_parse_type(e, 'ssc'), 'node', e); %#ok<AGROW>
  end
end
%=============================================================================
