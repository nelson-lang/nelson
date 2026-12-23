%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function disp(sys)
  disp(['  ', sprintf(_('%s with properties:'), class(sys))]);
  disp(' ');
  disp(propertiesText(sys));
end
%=============================================================================
