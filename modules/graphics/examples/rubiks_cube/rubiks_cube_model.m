%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function model = rubiks_cube_model()
  % Geometry and move tables of a 3x3x3 cube described by its 54 stickers.
  %
  % Faces are numbered U R F D L B (1..6). A sticker is a location on the
  % cube: the centre of its cubie (coordinates in -1..1) plus the outward
  % normal of the face it sits on. A cube state is a 1x54 vector holding the
  % face number whose colour each location shows; the solved state is
  % model.stickerFace. A move is the permutation perm with
  % newState = state(perm), and dest is its inverse: the sticker at
  % location k goes to location dest(k).
  %
  % Move m = 3 * (face - 1) + turn, turn 1 = clockwise quarter, 2 = half,
  % 3 = anticlockwise quarter (seen from outside the face).
  model.faceNames = 'URFDLB';
  model.normals = [0 0 1; 1 0 0; 0 -1 0; 0 0 -1; -1 0 0; 0 1 0];
  % In-face directions for reading a face as a 3x3 grid on the unfolded net.
  rightVectors = [1 0 0; 0 1 0; 1 0 0; 1 0 0; 0 -1 0; -1 0 0];
  downVectors = [0 -1 0; 0 0 -1; 0 0 -1; 0 1 0; 0 0 -1; 0 0 -1];
  netOffsets = [3 0; 6 3; 3 3; 3 6; 0 3; 9 3];

  model.stickerFace = zeros(1, 54);
  model.stickerPos = zeros(54, 3);
  model.stickerNormal = zeros(54, 3);
  model.netXY = zeros(54, 2);
  for face = 1:6
    for row = 0:2
      for col = 0:2
        k = 9 * (face - 1) + 3 * row + col + 1;
        model.stickerFace(k) = face;
        model.stickerNormal(k, :) = model.normals(face, :);
        model.stickerPos(k, :) = model.normals(face, :) + ...
          (col - 1) * rightVectors(face, :) + (row - 1) * downVectors(face, :);
        model.netXY(k, :) = netOffsets(face, :) + [col row];
      end
    end
  end

  keyToSticker = zeros(1, 729);
  keyToSticker(stickerKey(model.stickerPos, model.stickerNormal)) = 1:54;

  model.movePerm = zeros(18, 54, 'uint8');
  model.moveDest = zeros(18, 54, 'uint8');
  model.moveNames = cell(1, 18);
  model.moveFace = zeros(1, 18);
  model.moveTurn = zeros(1, 18);
  % Signed rotation angle (degrees) about the face normal, for animation.
  model.moveAngle = zeros(1, 18);
  suffixes = {'', '2', ''''};
  for face = 1:6
    normal = model.normals(face, :);
    rotation = axisRotation(normal, -pi / 2);
    inLayer = model.stickerPos * normal' > 0.5;
    dest = 1:54;
    newPos = round(model.stickerPos(inLayer, :) * rotation');
    newNormal = round(model.stickerNormal(inLayer, :) * rotation');
    dest(inLayer) = keyToSticker(stickerKey(newPos, newNormal));
    quarter = dest;
    for turn = 1:3
      m = 3 * (face - 1) + turn;
      perm = zeros(1, 54);
      perm(dest) = 1:54;
      model.moveDest(m, :) = dest;
      model.movePerm(m, :) = perm;
      model.moveNames{m} = [model.faceNames(face), suffixes{turn}];
      model.moveFace(m) = face;
      model.moveTurn(m) = turn;
      model.moveAngle(m) = -90 * turn + 360 * (turn == 3);
      dest = quarter(dest);
    end
  end
end
%=============================================================================
function key = stickerKey(pos, normal)
  digits = [pos, normal] + 1;
  key = digits * (3 .^ (5:-1:0))' + 1;
end
%=============================================================================
function rotation = axisRotation(axisVector, angle)
  n = axisVector(:);
  cross = [0 -n(3) n(2); n(3) 0 -n(1); -n(2) n(1) 0];
  rotation = cos(angle) * eye(3) + sin(angle) * cross + (1 - cos(angle)) * (n * n');
end
%=============================================================================
