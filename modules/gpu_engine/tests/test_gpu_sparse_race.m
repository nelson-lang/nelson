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
raceFigureVisible = 'off';
raceContinuous = false;
raceSize = 60;
raceChunk = 10;
raceTolerance = 1e-3;
rng(3);
run([modulepath('gpu_engine', 'root'), '/examples/gpu_sparse_race.m']);
assert_istrue(isgraphics(raceFigure));
assert_istrue(raceState{1}.done && raceState{2}.done);
% both sides reach the tolerance with the same iterations and the same potential
assert_istrue(raceState{1}.residuals(end) <= 1e-3);
assert_istrue(raceState{2}.residuals(end) <= 1e-3);
assert_isequal(raceState{1}.iterations, raceState{2}.iterations);
assert_istrue(max(abs(double(gather(raceState{1}.x)) - raceState{2}.x)) < 1e-3);
assert_isequal(numel(raceState{2}.x), nnz(~raceFixed));
% the potential stays between the charges
assert_istrue(all(abs(raceState{2}.x) <= 1 + 1e-6));
delete(raceFigure);
drawnow();
%=============================================================================
