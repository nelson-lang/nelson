%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Web figures (web desktop, WebAssembly) are drawn by the browser page: rendererinfo
% returns the renderer the page reported. Desktop figure windows are drawn with OpenGL.
webFigures = strcmpi(getenv('NELSON_UNITTEST_LAUNCHER'), 'webview') || iswasm() ...
  || strcmp(getenv('NELSON_PORTABLE_TEST_RUN'), '1');
skip_testsuite(~webFigures, ...
  'Web figures only: desktop figure windows are drawn with OpenGL.');
%=============================================================================
previous = rendererinfo();
cleanup = onCleanup(@() __web_renderer_info__(previous)); %#ok<NLS0004>
f = figure('Visible', 'off');
ax = axes('Parent', f);
%=============================================================================
reported = struct('GraphicsRenderer', 'WebGL', 'Vendor', 'Google Inc. (Qualcomm)', ...
  'Version', 'WebGL 2.0 (OpenGL ES 3.0 Chromium)', 'RendererDevice', 'ANGLE (Qualcomm)', ...
  'Details', struct('HardwareSupportLevel', 'Full', 'SupportsGraphicsSmoothing', true, ...
  'MaxTextureSize', 16384, 'MaxFrameBufferSize', 8192));
__web_renderer_info__(reported);
info = rendererinfo(ax);
assert_isequal(info.GraphicsRenderer, 'WebGL');
assert_isequal(info.Vendor, 'Google Inc. (Qualcomm)');
assert_isequal(info.Version, 'WebGL 2.0 (OpenGL ES 3.0 Chromium)');
assert_isequal(info.RendererDevice, 'ANGLE (Qualcomm)');
assert_isequal(info.Details.HardwareSupportLevel, 'Full');
assert_isequal(info.Details.SupportsGraphicsSmoothing, true);
assert_isequal(info.Details.SupportsDepthPeelTransparency, false);
assert_isequal(info.Details.MaxTextureSize, 16384);
assert_isequal(info.Details.MaxFrameBufferSize, 8192);
assert_isequal(rendererinfo(), info);
%=============================================================================
% a page without WebGL draws with a 2D canvas: nothing to detail
__web_renderer_info__(struct('GraphicsRenderer', 'Canvas', 'Details', []));
info = rendererinfo(ax);
assert_isequal(info.GraphicsRenderer, 'Canvas');
assert_istrue(isempty(info.Details));
%=============================================================================
assert_checkerror('__web_renderer_info__(3)', 'Expected a scalar structure.');
close(f);
%=============================================================================
