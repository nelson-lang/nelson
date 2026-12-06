%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function skip_if_no_graphics_renderer(reason)
  % Frame, pixel and presentation tests need a renderer that draws the figures.
  % A host without a GPU driver and without a software OpenGL library has no
  % usable OpenGL 2.0 context: figure windows stay blank and no frame is ever
  % presented. That is an environment fault, not a Nelson defect: skip
  % instead of failing. A software rasterizer draws the figures: it runs.
  if nargin < 1
    reason = 'figure rendering';
  end
  info = rendererinfo();
  skip_testsuite(strcmp(info.GraphicsRenderer, 'None'), ...
    ['No graphics renderer (', reason, '): no usable OpenGL context draws the figures.']);
end
%=============================================================================
