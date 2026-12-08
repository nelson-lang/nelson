%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function row = dataTipTextRow(label, value, format)
  % dataTipTextRow(label, value) and dataTipTextRow(label, value, format)
  narginchk(2, 3);
  if nargin < 3
    row = nelson.graphics.datatip.DataTipTextRow(label, value);
  else
    row = nelson.graphics.datatip.DataTipTextRow(label, value, format);
  end
end
%=============================================================================
