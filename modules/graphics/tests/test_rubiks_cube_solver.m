%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Cube model and layer by layer solver of the rubiks_cube example. No figure
% needed: everything here is plain computation.
%=============================================================================
examplePath = [modulepath('graphics'), '/examples/rubiks_cube'];
previousPath = addpath(examplePath);
cleanupPath = onCleanup(@() path(previousPath));
model = rubiks_cube_model();
solved = model.stickerFace;
%=============================================================================
% Every face turn has order four; a half turn is two quarter turns.
for face = 1:6
  quarter = model.movePerm(3 * face - 2, :);
  state = solved;
  for k = 1:4
    state = state(quarter);
  end
  assert_isequal(state, solved);
  assert_isequal(model.movePerm(3 * face - 1, :), quarter(quarter));
  assert_isequal(model.movePerm(3 * face, :), quarter(quarter(quarter)));
end
%=============================================================================
% R lifts the front right column onto U.
state = solved(model.movePerm(strcmp(model.moveNames, 'R'), :));
assert_isequal(state([3 6 9]), [3 3 3]);
assert_isequal(state([1 2 4 5 7 8]), ones(1, 6));
%=============================================================================
% A solved cube needs no move.
solution = rubiks_cube_solve(model, solved);
assert_isequal(numel(solution.moves), 0);
assert_isequal(numel(solution.phaseNames), 7);
%=============================================================================
% Random scrambles are solved, stage after stage, without redundant turns.
rng(20261203);
for trial = 1:25
  scramble = randi(18, 1, 30);
  state = solved;
  for m = scramble
    state = state(model.movePerm(m, :));
  end
  solution = rubiks_cube_solve(model, state);
  for m = solution.moves
    state = state(model.movePerm(m, :));
  end
  assert_isequal(state, solved);
  assert_isequal(numel(solution.phases), numel(solution.moves));
  assert_istrue(all(diff(solution.phases) >= 0));
  assert_istrue(numel(solution.moves) <= solution.rawCount);
  assert_istrue(numel(solution.moves) < 200);
  assert_istrue(all(diff(model.moveFace(solution.moves)) ~= 0));
end
%=============================================================================
% Colours that no cube can show are refused, with the reason.
assert_checkerror('rubiks_cube_solve(model, solved(1:50))', ...
  'A cube state is 54 face numbers in 1..6.');
assert_checkerror('rubiks_cube_solve(model, ones(1, 54))', ...
  'Each centre must keep the colour of its own face.');
state = solved;
state([1 2]) = [2 2];
assert_checkerror('rubiks_cube_solve(model, state)', ...
  'Every colour must appear exactly 9 times.');
% Stickers 1 (U) and 10 (R) belong to different corners: swapping them
% gives the ULB corner the colours U, R and B.
state = solved;
state([1 10]) = solved([10 1]);
assert_checkerror('rubiks_cube_solve(model, state)', ...
  'The ULB piece shows colours that never meet on a real cube.');
%=============================================================================
% The three invariants of a real cube, on top of a scramble.
scrambled = solved;
for m = randi(18, 1, 30)
  scrambled = scrambled(model.movePerm(m, :));
end
% UF edge: U sticker 8 and F sticker 20.
state = solved;
state([8 20]) = solved([20 8]);
assert_checkerror('rubiks_cube_solve(model, state)', ...
  'This cube cannot be solved: one edge is flipped.');
% UFR corner: U sticker 9, F sticker 21, R sticker 10.
state = solved;
state([9 21 10]) = solved([21 10 9]);
assert_checkerror('rubiks_cube_solve(model, state)', ...
  'This cube cannot be solved: a corner is twisted.');
% Swap the UF and UR edges.
state = solved;
state([8 6 20 11]) = solved([6 8 11 20]);
assert_checkerror('rubiks_cube_solve(model, state)', ...
  'This cube cannot be solved: two pieces are swapped.');
% The same defects stay detected after any sequence of turns.
for m = randi(18, 1, 30)
  state = state(model.movePerm(m, :));
end
assert_checkerror('rubiks_cube_solve(model, state)', ...
  'This cube cannot be solved: two pieces are swapped.');
solution = rubiks_cube_solve(model, scrambled);
assert_istrue(numel(solution.moves) > 0);
%=============================================================================
