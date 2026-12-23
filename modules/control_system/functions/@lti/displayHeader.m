%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function displayHeader(name)
  % name of the displayed variable, then an empty line
  isLoose = strcmp(format().LineSpacing, 'loose');
  if ~isempty(name)
    if isLoose
      disp(' ');
    end
    disp([name, ' =']);
  end
  if isLoose
    disp(' ');
  end
end
%=============================================================================
