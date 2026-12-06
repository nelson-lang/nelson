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
fields = {'GraphicsRenderer'; 'Vendor'; 'Version'; 'RendererDevice'; 'Details'};
detailFields = {'HardwareSupportLevel'; 'SupportsDepthPeelTransparency'; ...
  'SupportsAlignVertexCenters'; 'SupportsGraphicsSmoothing'; 'MaxTextureSize'; ...
  'MaxFrameBufferSize'};
renderers = {'OpenGL', 'OpenGL Software', 'WebGL', 'WebGL Software', 'Canvas', 'None'};
%=============================================================================
% renderer of the session
info = rendererinfo();
assert_istrue(isstruct(info));
assert_isequal(size(info), [1 1]);
assert_isequal(fieldnames(info), fields);
assert_istrue(any(strcmp(info.GraphicsRenderer, renderers)));
assert_istrue(ischar(info.Vendor));
assert_istrue(ischar(info.Version));
assert_istrue(ischar(info.RendererDevice));
if any(strcmp(info.GraphicsRenderer, {'Canvas', 'None'}))
  % nothing to detail without an OpenGL or WebGL renderer
  assert_istrue(isstruct(info.Details));
  assert_istrue(isempty(info.Details));
else
  assert_isequal(fieldnames(info.Details), detailFields);
  assert_istrue(any(strcmp(info.Details.HardwareSupportLevel, {'Full', 'Basic', 'None'})));
  assert_istrue(islogical(info.Details.SupportsDepthPeelTransparency));
  assert_istrue(islogical(info.Details.SupportsAlignVertexCenters));
  assert_istrue(islogical(info.Details.SupportsGraphicsSmoothing));
  assert_istrue(info.Details.MaxTextureSize > 0);
  assert_istrue(info.Details.MaxFrameBufferSize > 0);
  % a software rasterizer uses no graphics hardware
  software = any(strcmp(info.GraphicsRenderer, {'OpenGL Software', 'WebGL Software'}));
  assert_isequal(strcmp(info.Details.HardwareSupportLevel, 'None'), software);
end
%=============================================================================
% renderer of each target: one structure per object, the renderer of its figure
f = figure('Visible', 'off');
ax1 = subplot(1, 2, 1);
ax2 = subplot(1, 2, 2);
p = plot(ax1, 1:3);
targets = rendererinfo([ax1, ax2]);
assert_isequal(size(targets), [1 2]);
assert_isequal(fieldnames(targets), fields);
assert_isequal(targets(1), targets(2));
assert_isequal(rendererinfo(p), targets(1));
assert_isequal(rendererinfo(f), targets(1));
% the figures of the session are drawn by the renderer of the session
assert_isequal(targets(1), info);
close(f);
%=============================================================================
msg = 'Expected axes, chart or figure graphics object.';
assert_checkerror('rendererinfo(groot())', msg);
assert_checkerror('rendererinfo(3)', msg);
assert_checkerror('rendererinfo(ax1)', msg);
assert_checkerror('rendererinfo(1, 2)', _('Too many input arguments.'));
%=============================================================================
