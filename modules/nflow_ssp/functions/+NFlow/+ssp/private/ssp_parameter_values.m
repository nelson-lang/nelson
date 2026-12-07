%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function pv = ssp_parameter_values(ps, pv)
  % Add the parameters of a parsed parameter set (ssp_parse_ssv) to the
  % structure pv: numeric values as double, Boolean values as logical, the
  % other values as written. Names are made valid field names.
  for k = 1:numel(ps.parameters)
    p = ps.parameters(k);
    if isempty(p.name)
      continue
    end
    v = p.type.value;
    if islogical(v)
      v = logical(v);
    elseif isnumeric(v)
      v = double(v);
    else
      v = p.type.text;
    end
    pv.(regexprep(p.name, '[^a-zA-Z0-9_]', '_')) = v;
  end
end
%=============================================================================
