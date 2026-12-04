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
% One full show (intro, scramble, solve, finale) with single-frame animations.
rubikFigureVisible = 'off';
rubikAnimationEnabled = true;
rubikAnimationContinuous = false;
rubikSoundEnabled = false;
rubikTimeScale = 0;
rubikSeed = 20261203;
run([modulepath('graphics'), '/examples/rubiks_cube/rubiks_cube.m']);

assert_istrue(isgraphics(rubikFigure));
assert_istrue(isgraphics(rubik.stickers));
assert_isequal(rubik.colors, rubikModel.stickerFace);
assert_istrue(isempty(rubik.plan));
assert_isequal(size(get(rubik.stickers, 'FaceVertexCData')), [54 3]);
assert_isequal(get(rubik.stageCounter, 'String'), 'SOLVED');
delete(rubikFigure);
drawnow();
%=============================================================================
