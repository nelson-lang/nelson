%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
raymarchFigureVisible = 'off';
raymarchFrames = 2;
raymarchContinuous = false;
raymarchWidth = 64;
raymarchHeight = 40;
run([modulepath('gpu_engine', 'root'), '/examples/gpu_raymarching_shader.m']);
assert_istrue(isgraphics(raymarchFigure));
frame = get(raymarchHandle, 'CData');
assert_isequal(size(frame), [40 64 3]);
assert_istrue(all(frame(:) >= 0 & frame(:) <= 1));
% the scene is lit: not a uniform picture
assert_istrue(std(frame(:)) > 0.02);
delete(raymarchFigure);
drawnow();
%=============================================================================
