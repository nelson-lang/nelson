%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function v = ssp_schema_version(version)
  % Schema family ('1.0' or '2.0') of an SSP version attribute ('' if unknown).
  version = strtrim(char(version));
  if ~isempty(regexp(version, '^1\.0(\.\d+)?$', 'once'))
    v = '1.0';
  elseif ~isempty(regexp(version, '^2\.0(\.\d+)?$', 'once'))
    v = '2.0';
  else
    v = '';
  end
end
%=============================================================================
