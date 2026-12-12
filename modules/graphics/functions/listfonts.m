%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function fonts = listfonts(h)
  % installed font families, the generic names Nelson resolves and the font of h
  narginchk(0, 1);
  fonts = [nelson.graphics.internal.listFonts(); genericFontNames()];
  if nargin == 1 && isscalar(h) && isgraphics(h) && isprop(h, 'FontName')
    fonts = [fonts; {char(get(h, 'FontName'))}];
  end
  [~, order] = unique(lower(fonts), 'stable');
  fonts = fonts(order);
  [~, order] = sort(lower(fonts));
  fonts = fonts(order);
end
%=============================================================================
function names = genericFontNames()
  names = {'Courier'; 'Helvetica'; 'Monospaced'; 'MS Sans Serif'; 'SansSerif'; 'Serif'; 'Times'};
end
%=============================================================================
