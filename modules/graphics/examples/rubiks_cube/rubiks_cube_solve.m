%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function solution = rubiks_cube_solve(model, colors)
  % Solve a cube state layer by layer, the way a beginner learns it.
  %
  % colors is a 1x54 state (see rubiks_cube_model). The first layer is built
  % on D, the last layer on U. Each of the seven stages is reached piece by
  % piece: a breadth-first search over a few face turns and classic
  % algorithms finds the shortest way to place one more piece without
  % breaking the pieces already placed. Only the stickers that matter are
  % tracked, and the whole search frontier moves in one indexing operation.
  %
  % solution fields: moves (move indices), phases (stage of each move),
  % phaseNames, rawCount (moves before cancelling redundant turns).
  location = stickerLocations(model, colors);
  phaseNames = {'White cross', 'First layer corners', 'Second layer', ...
    'Yellow cross', 'Yellow face', 'Last layer corners', 'Last layer edges'};

  dEdges = slotStickers(model, [0 -1 -1; 1 0 -1; 0 1 -1; -1 0 -1]);
  dCorners = slotStickers(model, [1 -1 -1; 1 1 -1; -1 1 -1; -1 -1 -1]);
  midEdges = slotStickers(model, [1 -1 0; 1 1 0; -1 1 0; -1 -1 0]);
  uEdges = slotStickers(model, [0 -1 1; 1 0 1; 0 1 1; -1 0 1]);
  uCorners = slotStickers(model, [1 -1 1; 1 1 1; -1 1 1; -1 -1 1]);
  % Slots of the first two layers, as (front face, right face) pairs.
  slotFaces = {'F', 'R'; 'R', 'B'; 'B', 'L'; 'L', 'F'};

  faceTurns = basicActions(model, 1:18);
  uTurns = basicActions(model, 1:3);

  moves = zeros(1, 0);
  phases = zeros(1, 0);

  % Stage 1: white edges around the D centre.
  [location, found] = placePieces(location, {}, dEdges, faceTurns, 7);
  [moves, phases] = appendMoves(moves, phases, found, 1);
  done = dEdges;

  % Stage 2: white corners, inserted from the U layer.
  actions = uTurns;
  for s = 1:4
    x = slotFaces{s, 1};
    y = slotFaces{s, 2};
    actions = [actions, algorithmActions(model, {[y, ' U ', y, ''''], ...
      [x, ''' U'' ', x], [y, ' U2 ', y, ''' U'' ', y, ' U ', y, '''']})]; %#ok<AGROW>
  end
  [location, found] = placePieces(location, done, dCorners, actions, 5);
  [moves, phases] = appendMoves(moves, phases, found, 2);
  done = [done, dCorners];

  % Stage 3: middle layer edges, with the right and left insertions.
  actions = uTurns;
  for s = 1:4
    x = slotFaces{s, 1};
    y = slotFaces{s, 2};
    rightInsert = sprintf('U %s U'' %s'' U'' %s'' U %s', y, y, x, x);
    leftInsert = sprintf('U'' %s'' U %s U %s U'' %s''', x, x, y, y);
    actions = [actions, algorithmActions(model, {rightInsert, leftInsert})]; %#ok<AGROW>
  end
  [location, found] = placePieces(location, done, midEdges, actions, 5);
  [moves, phases] = appendMoves(moves, phases, found, 3);
  done = cellToRows([done, midEdges]);

  % Stage 4: yellow cross (orient the U edges).
  upSticker = upFacingStickers(model, uEdges);
  actions = [uTurns, algorithmActions(model, {'F R U R'' U'' F''', 'F U R U'' R'' F'''})];
  goal = @(F, tracked) orientedGoal(model, F, tracked, done, upSticker);
  [location, found] = searchGoal(location, [done, cellToRows(uEdges)], ...
    actions, goal, 7);
  [moves, phases] = appendMoves(moves, phases, {found}, 4);

  % Stage 5: yellow face (orient the U corners) with Sune and anti-Sune.
  upSticker = [upSticker, upFacingStickers(model, uCorners)];
  lastLayer = [cellToRows(uEdges), cellToRows(uCorners)];
  actions = [uTurns, algorithmActions(model, {'R U R'' U R U2 R''', 'R U2 R'' U'' R U'' R'''})];
  goal = @(F, tracked) orientedGoal(model, F, tracked, done, upSticker);
  [location, found] = searchGoal(location, [done, lastLayer], actions, goal, 7);
  [moves, phases] = appendMoves(moves, phases, {found}, 5);

  % Stage 6: last layer corners in place with the A permutations.
  cornersDone = [done, cellToRows(uCorners)];
  actions = [uTurns, algorithmActions(model, {'R'' F R'' B2 R F'' R'' B2 R2', ...
    'R2 B2 R F R'' B2 R F'' R'})];
  goal = @(F, tracked) orientedGoal(model, F, tracked, cornersDone, upSticker);
  [location, found] = searchGoal(location, [done, lastLayer], actions, goal, 7);
  [moves, phases] = appendMoves(moves, phases, {found}, 6);

  % Stage 7: last layer edges with the U permutations.
  actions = [uTurns, algorithmActions(model, {'R U'' R U R U R U'' R'' U'' R2', ...
    'R2 U R U R'' U'' R'' U'' R'' U R'''})];
  allPieces = [done, lastLayer];
  goal = @(F, tracked) orientedGoal(model, F, tracked, allPieces, []);
  [location, found] = searchGoal(location, allPieces, actions, goal, 7);
  [moves, phases] = appendMoves(moves, phases, {found}, 7);

  if ~isequal(double(location), 1:54)
    error('Nelson:rubiks_cube:unsolved', 'The solver did not reach the solved cube.');
  end
  solution.rawCount = numel(moves);
  [solution.moves, solution.phases] = cancelMoves(model, moves, phases);
  solution.phaseNames = phaseNames;
end
%=============================================================================
function location = stickerLocations(model, rawColors)
  % location(h) is where the sticker whose home is h currently sits. The
  % colours are checked first, so a hand-painted cube gets a precise reason
  % when it cannot be solved.
  colors = double(rawColors(:)');
  if numel(colors) ~= 54 || any(colors < 1 | colors > 6 | colors ~= fix(colors))
    error('Nelson:rubiks_cube:invalidColors', 'A cube state is 54 face numbers in 1..6.');
  end
  isCenter = sum(abs(model.stickerPos), 2)' == 1;
  if ~isequal(colors(isCenter), model.stickerFace(isCenter))
    error('Nelson:rubiks_cube:movedCenter', 'Each centre must keep the colour of its own face.');
  end
  if any(accumarray(colors(:), 1, [6 1]) ~= 9)
    error('Nelson:rubiks_cube:colorCount', 'Every colour must appear exactly 9 times.');
  end
  home = zeros(1, 54);
  home(isCenter) = find(isCenter);
  [~, ~, pieceId] = unique(model.stickerPos, 'rows');
  pieces = unique(pieceId(~isCenter))';
  owner = zeros(1, max(pieceId));
  for piece = pieces
    slot = find(pieceId == piece)';
    match = 0;
    for other = pieces
      otherSlot = find(pieceId == other)';
      if numel(otherSlot) == numel(slot) && ...
          isequal(sort(model.stickerFace(otherSlot)), sort(colors(slot)))
        match = other;
        break
      end
    end
    if match == 0
      error('Nelson:rubiks_cube:impossiblePiece', ...
        'The %s piece shows colours that never meet on a real cube.', slotName(model, slot));
    end
    if owner(match) ~= 0
      error('Nelson:rubiks_cube:duplicatePiece', 'The %s and %s pieces show the same colours.', ...
        slotName(model, find(pieceId == owner(match))'), slotName(model, slot));
    end
    owner(match) = piece;
    otherSlot = find(pieceId == match)';
    for s = slot
      home(s) = otherSlot(model.stickerFace(otherSlot) == colors(s));
    end
  end
  checkSolvable(model, home, pieceId, owner);
  location = zeros(1, 54, 'uint8');
  location(home) = 1:54;
end
%=============================================================================
function checkSolvable(model, home, pieceId, owner)
  % The three invariants of the face turns: total edge flip is even, total
  % corner twist is a multiple of three, and the corner and edge
  % permutations have the same parity.
  flips = 0;
  twists = 0;
  pieceCount = accumarray(pieceId(:), 1)';
  for piece = find(pieceCount > 1)
    slot = find(pieceId == piece)';
    reference = referenceSticker(model, slot);
    if pieceCount(piece) == 2
      flips = flips + (referenceSticker(model, [home(reference), otherOf(home, slot, reference)]) ...
        ~= home(reference));
    else
      ordered = cornerOrder(model, slot, reference);
      twists = twists + find(model.stickerFace(home(ordered)) == 1 | ...
        model.stickerFace(home(ordered)) == 4) - 1;
    end
  end
  if mod(flips, 2) ~= 0
    error('Nelson:rubiks_cube:flippedEdge', 'This cube cannot be solved: one edge is flipped.');
  end
  if mod(twists, 3) ~= 0
    error('Nelson:rubiks_cube:twistedCorner', 'This cube cannot be solved: a corner is twisted.');
  end
  edgeParity = permutationParity(owner, pieceCount == 2);
  cornerParity = permutationParity(owner, pieceCount == 3);
  if edgeParity ~= cornerParity
    error('Nelson:rubiks_cube:swappedPieces', 'This cube cannot be solved: two pieces are swapped.');
  end
end
%=============================================================================
function sticker = referenceSticker(model, slot)
  % The U or D sticker of a piece, or its F or B sticker for a middle edge.
  faces = model.stickerFace(slot);
  sticker = slot(faces == 1 | faces == 4);
  if isempty(sticker)
    sticker = slot(faces == 3 | faces == 6);
  end
end
%=============================================================================
function other = otherOf(home, slot, reference)
  other = home(slot(slot ~= reference));
end
%=============================================================================
function ordered = cornerOrder(model, slot, reference)
  % The three stickers of a corner, reference first, in one fixed handedness.
  rest = slot(slot ~= reference);
  ordered = [reference, rest];
  if det(model.stickerNormal(ordered, :)) < 0
    ordered = [reference, rest([2 1])];
  end
end
%=============================================================================
function parity = permutationParity(owner, selected)
  % owner(target) = piece sitting in the slot of target, over the pieces of
  % one kind; the parity is the number of even-length cycles, modulo two.
  targets = find(selected);
  [~, image] = ismember(owner(targets), targets);
  seen = false(1, numel(targets));
  parity = 0;
  for start = 1:numel(targets)
    if seen(start)
      continue
    end
    cycleLength = 0;
    k = start;
    while ~seen(k)
      seen(k) = true;
      k = image(k);
      cycleLength = cycleLength + 1;
    end
    parity = mod(parity + cycleLength - 1, 2);
  end
end
%=============================================================================
function name = slotName(model, slot)
  name = model.faceNames(sort(model.stickerFace(slot)));
end
%=============================================================================
function pieces = slotStickers(model, positions)
  pieces = cell(1, size(positions, 1));
  for p = 1:size(positions, 1)
    pieces{p} = find(all(model.stickerPos == positions(p, :), 2))';
  end
end
%=============================================================================
function rows = cellToRows(pieces)
  rows = [pieces{:}];
end
%=============================================================================
function stickers = upFacingStickers(model, pieces)
  % Home stickers that belong on the U face, one per last layer piece.
  stickers = zeros(1, numel(pieces));
  for p = 1:numel(pieces)
    stickers(p) = pieces{p}(model.stickerFace(pieces{p}) == 1);
  end
end
%=============================================================================
function actions = basicActions(model, moveIds)
  actions = struct('dest', {}, 'moves', {}, 'face', {});
  for m = moveIds
    actions(end + 1) = struct('dest', model.moveDest(m, :), 'moves', m, ...
      'face', model.moveFace(m)); %#ok<AGROW>
  end
end
%=============================================================================
function actions = algorithmActions(model, algorithms)
  actions = struct('dest', {}, 'moves', {}, 'face', {});
  for a = 1:numel(algorithms)
    sequence = parseMoves(model, algorithms{a});
    dest = uint8(1:54);
    for m = sequence
      dest = model.moveDest(m, dest);
    end
    actions(end + 1) = struct('dest', dest, 'moves', sequence, 'face', 0); %#ok<AGROW>
  end
end
%=============================================================================
function sequence = parseMoves(model, text)
  tokens = strsplit(strtrim(text), ' ');
  sequence = zeros(1, numel(tokens));
  for t = 1:numel(tokens)
    sequence(t) = find(strcmp(model.moveNames, tokens{t}));
  end
end
%=============================================================================
function [location, found] = placePieces(location, done, pieces, actions, maxDepth)
  % Place the pieces one at a time, the easiest one first.
  found = {};
  remaining = pieces;
  doneRows = cellToRows(done);
  while ~isempty(remaining)
    tracked = [doneRows, cellToRows(remaining)];
    goal = @(F, t) anyPiecePlaced(F, t, doneRows, remaining);
    [location, sequence] = searchGoal(location, tracked, actions, goal, maxDepth);
    found{end + 1} = sequence; %#ok<AGROW>
    placed = cellfun(@(p) isequal(double(location(p)), p), remaining);
    doneRows = [doneRows, remaining{placed}]; %#ok<AGROW>
    remaining = remaining(~placed);
  end
end
%=============================================================================
function ok = anyPiecePlaced(F, tracked, doneRows, remaining)
  ok = all(F(:, 1:numel(doneRows)) == tracked(1:numel(doneRows)), 2);
  column = numel(doneRows);
  placed = false(size(F, 1), 1);
  for p = 1:numel(remaining)
    width = numel(remaining{p});
    columns = column + (1:width);
    placed = placed | all(F(:, columns) == tracked(columns), 2);
    column = column + width;
  end
  ok = ok & placed;
end
%=============================================================================
function ok = orientedGoal(model, F, tracked, homeRows, upStickers)
  % Pieces of homeRows are in place; upStickers lie somewhere on the U face.
  [~, homeColumns] = ismember(homeRows, tracked);
  ok = all(F(:, homeColumns) == homeRows, 2);
  if ~isempty(upStickers)
    [~, upColumns] = ismember(upStickers, tracked);
    upFace = model.stickerFace(double(F(:, upColumns)));
    ok = ok & all(reshape(upFace, [], numel(upColumns)) == 1, 2);
  end
end
%=============================================================================
function [location, sequence] = searchGoal(location, tracked, actions, goal, maxDepth)
  % Breadth-first search: the frontier is a matrix of tracked sticker
  % locations, one row per candidate sequence.
  frontier = location(tracked);
  paths = zeros(1, 0);
  lastFace = 0;
  depth = 0;
  while ~any(goal(frontier, tracked))
    depth = depth + 1;
    if depth > maxDepth
      error('Nelson:rubiks_cube:searchFailed', 'No sequence found within %d steps.', maxDepth);
    end
    nextFrontier = cell(1, numel(actions));
    nextPaths = cell(1, numel(actions));
    nextFace = cell(1, numel(actions));
    for a = 1:numel(actions)
      keep = true(size(frontier, 1), 1);
      face = actions(a).face;
      if face > 0
        opposite = mod(face + 2, 6) + 1;
        keep = lastFace ~= face & ~(lastFace == opposite & face < lastFace);
      end
      dest = actions(a).dest;
      moved = dest(frontier(keep, :));
      nextFrontier{a} = reshape(moved, [], numel(tracked));
      nextPaths{a} = [paths(keep, :), a * ones(nnz(keep), 1)];
      nextFace{a} = face * ones(nnz(keep), 1);
    end
    frontier = vertcat(nextFrontier{:});
    paths = vertcat(nextPaths{:});
    lastFace = vertcat(nextFace{:});
    if size(frontier, 1) > 20000
      [frontier, keepRows] = unique(frontier, 'rows', 'stable');
      paths = paths(keepRows, :);
      lastFace = lastFace(keepRows);
    end
  end
  hit = find(goal(frontier, tracked), 1);
  sequence = zeros(1, 0);
  for a = paths(hit, :)
    sequence = [sequence, actions(a).moves]; %#ok<AGROW>
    location = actions(a).dest(location);
  end
end
%=============================================================================
function [moves, phases] = appendMoves(moves, phases, sequences, phase)
  sequence = [sequences{:}];
  moves = [moves, sequence];
  phases = [phases, phase * ones(1, numel(sequence))];
end
%=============================================================================
function [moves, phases] = cancelMoves(model, moves, phases)
  % Merge turns of one face, also across a turn of the opposite face.
  outMoves = zeros(1, 0);
  outPhases = zeros(1, 0);
  for k = 1:numel(moves)
    face = model.moveFace(moves(k));
    turn = model.moveTurn(moves(k));
    target = 0;
    n = numel(outMoves);
    if n >= 1 && model.moveFace(outMoves(n)) == face
      target = n;
    elseif n >= 2 && model.moveFace(outMoves(n - 1)) == face && ...
        model.moveFace(outMoves(n)) == mod(face + 2, 6) + 1
      target = n - 1;
    end
    if target == 0
      outMoves(end + 1) = moves(k); %#ok<AGROW>
      outPhases(end + 1) = phases(k); %#ok<AGROW>
      continue
    end
    total = mod(model.moveTurn(outMoves(target)) + turn, 4);
    if total == 0
      outMoves(target) = [];
      outPhases(target) = [];
    else
      outMoves(target) = 3 * (face - 1) + total;
    end
  end
  moves = outMoves;
  phases = outPhases;
end
%=============================================================================
