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
turingFigureVisible = 'off';
turingFrames = 3;
turingContinuous = false;
turingSize = 48;
turingStepsPerFrame = 5;
run([modulepath('gpu_engine', 'root'), '/examples/gpu_turing_patterns.m']);
assert_istrue(isgraphics(turingFigure));
picture = get(turingImage, 'CData');
assert_isequal(size(picture), [48 48]);
assert_istrue(all(isfinite(picture(:))));
assert_istrue(all(picture(:) >= 0 & picture(:) <= 1));
assert_isequal(turingStep, 15);
% the demo reports whether it ran on the GPU or fell back to the CPU
assert_istrue(strcmp(turingLabel, 'GPU') || strcmp(turingLabel, 'CPU'));
delete(turingFigure);
drawnow();
%=============================================================================
