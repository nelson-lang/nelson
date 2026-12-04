%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Scramble a 3x3 cube, or paint your own on the unfolded net, then watch it
% solved layer by layer, stage by stage.
if ~exist('rubikFigureVisible', 'var')
  rubikFigureVisible = 'on';
end
if ~exist('rubikAnimationEnabled', 'var')
  rubikAnimationEnabled = true;
end
if ~exist('rubikAnimationContinuous', 'var')
  rubikAnimationContinuous = strcmp(rubikFigureVisible, 'on');
end
if ~exist('rubikSoundEnabled', 'var')
  rubikSoundEnabled = strcmp(rubikFigureVisible, 'on');
end
% Multiplies every animation length; 0 plays each animation in one frame.
if ~exist('rubikTimeScale', 'var')
  rubikTimeScale = 1;
end
if ~exist('rubikScrambleLength', 'var')
  rubikScrambleLength = 25;
end
if ~exist('rubikSeed', 'var')
  rubikSeed = [];
end
if isempty(rubikSeed)
  rng('shuffle');
else
  rng(rubikSeed);
end

% The cube model and the solver live next to this script.
addpath(fileparts(mfilename('fullpath')));
rubikModel = rubiks_cube_model();
rubik = rubikCreateScene(rubikModel, rubikFigureVisible, rubikTimeScale, ...
  rubikSoundEnabled);
rubikFigure = rubik.figure;

if rubikAnimationEnabled
  rubik = rubikIntro(rubik);
  rubikAuto = true;
  while ~rubik.closed
    if rubikAuto
      rubik = rubikScramble(rubik, rubikScrambleLength);
      rubik = rubikHold(rubik, 0.9);
      if isempty(rubik.request)
        rubik = rubikStartSolve(rubik, false);
        rubik = rubikPlayPlan(rubik, false);
      end
      rubik = rubikHold(rubik, 3.0);
      if isempty(rubik.request) && ~rubik.closed && ~rubikAnimationContinuous
        break
      end
    end
    if ~isempty(rubik.request)
      % Any button press hands the show over to the user.
      rubikAuto = false;
      rubikRequest = rubik.request;
      rubik.request = '';
      switch rubikRequest
        case 'scramble'
          rubik = rubiks_cube_editor(rubik, 'leave');
          rubik.plan = [];
          rubik = rubikScramble(rubik, rubikScrambleLength);
        case {'solve', 'step'}
          rubikStepMode = strcmp(rubikRequest, 'step');
          rubik = rubiks_cube_editor(rubik, 'leave');
          rubik = rubikStartSolve(rubik, rubikStepMode);
          rubik = rubikPlayPlan(rubik, rubikStepMode);
        case 'edit'
          if rubik.editing
            rubik = rubiks_cube_editor(rubik, 'leave');
          else
            rubik = rubikEnterEditor(rubik);
          end
      end
    elseif ~rubikAuto
      rubik = rubikPoll(rubik);
      rubik = rubikTick(rubik);
    end
  end
end
%=============================================================================
function rubik = rubikCreateScene(model, visible, timeScale, soundEnabled)
  background = [0.035 0.045 0.075];
  rubik.model = model;
  rubik.timeScale = timeScale;
  rubik.closed = false;
  rubik.request = '';
  rubik.plan = [];
  rubik.colors = model.stickerFace;
  % Up yellow, front green, the usual scheme seen with white underneath.
  rubik.palette = [1.00 0.84 0.10; 1.00 0.47 0.07; 0.07 0.66 0.30; ...
    0.95 0.96 0.97; 0.84 0.10 0.14; 0.08 0.34 0.88; 0.30 0.32 0.37];
  % The seventh colour marks a sticker not painted yet in the editor.
  rubik.blank = 7;
  rubik.stageColors = [0.92 0.95 1.00; 0.70 0.86 1.00; 0.42 0.82 0.96; ...
    1.00 0.88 0.30; 1.00 0.72 0.22; 0.99 0.54 0.32; 0.96 0.40 0.48];
  rubik.background = background;
  rubik.frameDuration = 1 / 60;
  rubik.frameClock = tic();

  rubik.figure = figure('Name', 'Cube solver', 'NumberTitle', 'off', ...
    'Color', background, 'Visible', 'off', 'Position', [110 70 1180 720]);
  rubik.axes = axes('Parent', rubik.figure, 'Position', [0 0.09 0.64 0.91], ...
    'Color', 'none');
  % Prevent accidental pan or rotate from disturbing the live animation.
  disableDefaultInteractivity(rubik.axes);
  axis(rubik.axes, 'off');
  set(rubik.axes, 'XLim', [-3 3], 'YLim', [-3 3], 'ZLim', [-3 3], ...
    'DataAspectRatio', [1 1 1], 'Projection', 'perspective', ...
    'CameraTarget', [0 0 0], 'CameraUpVector', [0 0 1], 'CameraViewAngle', 24);
  hold(rubik.axes, 'on');

  rubik.geom = rubikGeometry(model);
  rubik.body = patch('Parent', rubik.axes, 'Vertices', rubik.geom.bodyV0, ...
    'Faces', rubik.geom.bodyF, 'FaceColor', [0.055 0.058 0.068], ...
    'EdgeColor', 'none', 'FaceLighting', 'flat', 'AmbientStrength', 0.6, ...
    'DiffuseStrength', 0.4, 'SpecularStrength', 0.2, 'Clipping', 'off');
  rubik.stickers = patch('Parent', rubik.axes, 'Vertices', rubik.geom.stickerV0, ...
    'Faces', rubik.geom.stickerF, 'FaceVertexCData', rubik.palette(rubik.colors, :), ...
    'FaceColor', 'flat', 'EdgeColor', 'none', 'FaceLighting', 'flat', ...
    'AmbientStrength', 0.5, 'DiffuseStrength', 0.65, 'SpecularStrength', 0.55, ...
    'SpecularExponent', 20, 'Clipping', 'off');
  light(rubik.axes, 'Position', [3 -4 6], 'Style', 'infinite', 'Color', [1.00 0.97 0.92]);
  light(rubik.axes, 'Position', [-4 2 -5], 'Style', 'infinite', 'Color', [0.50 0.56 0.72]);
  % Confetti for the finale, one marker cloud per sticker colour.
  rubik.confetti = gobjects(1, 6);
  for c = 1:6
    rubik.confetti(c) = plot3(rubik.axes, NaN, NaN, NaN, 's', 'LineStyle', 'none', ...
      'MarkerSize', 6, 'MarkerFaceColor', rubik.palette(c, :), ...
      'MarkerEdgeColor', 'none', 'Clipping', 'off');
  end
  hold(rubik.axes, 'off');
  % tilt is the elevation added by dragging the cube with the mouse.
  rubik.camera = struct('azimuth', 28, 'elevation', 24, 'targetElevation', 24, ...
    'spin', 6, 'distance', 15.5, 'targetDistance', 15.5, 'tilt', 0, ...
    'targetTilt', 0, 'dragging', false);

  rubik.bannerAxes = axes('Parent', rubik.figure, 'Position', [0 0.87 0.64 0.11], ...
    'Color', 'none', 'XLim', [0 1], 'YLim', [0 1]);
  axis(rubik.bannerAxes, 'off');
  disableDefaultInteractivity(rubik.bannerAxes);
  rubik.banner = text(rubik.bannerAxes, 0.5, 0.5, '', 'HorizontalAlignment', 'center', ...
    'VerticalAlignment', 'middle', 'FontSize', 24, 'FontWeight', 'bold', ...
    'Color', background, 'Interpreter', 'none');
  rubik.bannerColor = [1 1 1];
  rubik.bannerLife = 0;
  rubik.bannerAge = 0;

  rubik = rubikCreatePanel(rubik);
  rubik = rubikCreateControls(rubik);
  rubik = rubikCreateSound(rubik, soundEnabled);
  rubik = rubikUpdateCamera(rubik);
  rubikShowColors(rubik, []);
  set(rubik.figure, 'Visible', visible);
  drawnow();
end
%=============================================================================
function geom = rubikGeometry(model)
  % Cubie bodies and rounded stickers, both drawn at their solved place;
  % turns and flights only move vertices, colours carry the cube state.
  cubies = unique(model.stickerPos, 'rows');
  half = 0.475;
  corners = [-1 -1 -1; 1 -1 -1; 1 1 -1; -1 1 -1; -1 -1 1; 1 -1 1; 1 1 1; -1 1 1];
  quads = [1 2 3 4; 5 6 7 8; 1 2 6 5; 2 3 7 6; 3 4 8 7; 4 1 5 8];
  count = size(cubies, 1);
  geom.cubies = cubies;
  geom.bodyV0 = zeros(8 * count, 3);
  geom.bodyF = zeros(6 * count, 4);
  geom.bodyIndex = cell(1, count);
  for c = 1:count
    rows = 8 * (c - 1) + (1:8);
    geom.bodyV0(rows, :) = cubies(c, :) + half * corners;
    geom.bodyF(6 * (c - 1) + (1:6), :) = quads + 8 * (c - 1);
    geom.bodyIndex{c} = rows;
  end
  size0 = 0.42;
  cut = 0.10;
  outline = [size0, -(size0 - cut); size0, size0 - cut; size0 - cut, size0; ...
    -(size0 - cut), size0; -size0, size0 - cut; -size0, -(size0 - cut); ...
    -(size0 - cut), -size0; size0 - cut, -size0];
  geom.stickerV0 = zeros(8 * 54, 3);
  geom.stickerF = reshape(1:8 * 54, 8, 54)';
  geom.stickerIndex = cell(1, count);
  stickerCubie = zeros(1, 54);
  for k = 1:54
    normal = model.stickerNormal(k, :);
    u = normal([3 1 2]);
    w = cross(normal, u);
    centre = model.stickerPos(k, :) + (half + 0.014) * normal;
    geom.stickerV0(8 * (k - 1) + (1:8), :) = centre + outline(:, 1) * u + outline(:, 2) * w;
    stickerCubie(k) = find(all(cubies == model.stickerPos(k, :), 2));
  end
  for c = 1:count
    owned = find(stickerCubie == c);
    geom.stickerIndex{c} = reshape(8 * (owned - 1) + (1:8)', 1, []);
  end
  geom.stickerCubie = stickerCubie;
end
%=============================================================================
function rubik = rubikCreatePanel(rubik)
  background = rubik.background;
  panel = axes('Parent', rubik.figure, 'Position', [0.655 0 0.345 1], ...
    'Color', 'none', 'XLim', [0 1], 'YLim', [0 1]);
  axis(panel, 'off');
  % The panel is text laid out in data units: it must never pan or zoom.
  disableDefaultInteractivity(panel);
  rubik.panel = panel;
  text(panel, 0.06, 0.945, 'LAYER BY LAYER SOLVER', 'FontSize', 10, ...
    'FontWeight', 'bold', 'Color', [0.48 0.54 0.66], 'Interpreter', 'none');
  rubik.stageCounter = text(panel, 0.06, 0.885, '', 'FontSize', 12, ...
    'FontWeight', 'bold', 'Color', rubik.stageColors(1, :), 'Interpreter', 'none');
  rubik.stageName = text(panel, 0.06, 0.83, 'Ready', 'FontSize', 22, ...
    'FontWeight', 'bold', 'Color', [0.95 0.97 1.00], 'Interpreter', 'none');
  % Seven segments, one per stage, filled as the solve progresses.
  rubik.segmentBack = gobjects(1, 7);
  rubik.segmentFill = gobjects(1, 7);
  rubik.segmentX = zeros(7, 2);
  gap = 0.012;
  width = (0.88 - 6 * gap) / 7;
  for s = 1:7
    x0 = 0.06 + (s - 1) * (width + gap);
    rubik.segmentX(s, :) = [x0, width];
    rubik.segmentBack(s) = patch(panel, x0 + [0 width width 0], [0.755 0.755 0.772 0.772], ...
      [0.13 0.15 0.21], 'EdgeColor', 'none');
    rubik.segmentFill(s) = patch(panel, x0 + [0 0 0 0], [0.755 0.755 0.772 0.772], ...
      rubik.stageColors(s, :), 'EdgeColor', 'none', 'Visible', 'off');
  end
  rubik.moveCount = text(panel, 0.06, 0.685, '0', 'FontSize', 34, 'FontWeight', 'bold', ...
    'Color', [0.95 0.97 1.00], 'Interpreter', 'none');
  rubik.moveCaption = text(panel, 0.06, 0.628, 'moves', 'FontSize', 11, ...
    'Color', [0.55 0.61 0.73], 'Interpreter', 'none');
  rubik.tokens = gobjects(1, 9);
  for slot = 1:9
    rubik.tokens(slot) = text(panel, 0.08 + (slot - 1) * 0.105, 0.55, '', ...
      'FontSize', 14, 'FontWeight', 'bold', 'HorizontalAlignment', 'center', ...
      'Color', [0.8 0.84 0.92], 'Interpreter', 'none');
  end
  rubik.tokenMarker = patch(panel, 0.5 + [-0.05 0.05 0.05 -0.05], [0.515 0.515 0.52 0.52], ...
    [1.00 0.82 0.30], 'EdgeColor', 'none', 'Visible', 'off');
  text(panel, 0.06, 0.47, 'UNFOLDED CUBE', 'FontSize', 10, 'FontWeight', 'bold', ...
    'Color', [0.48 0.54 0.66], 'Interpreter', 'none');

  rubik.netAxes = axes('Parent', rubik.figure, 'Position', [0.675 0.10 0.305 0.34], ...
    'Color', 'none');
  netGap = 0.07;
  square = [netGap netGap; 1 - netGap netGap; 1 - netGap 1 - netGap; netGap 1 - netGap];
  netV = zeros(4 * 54, 2);
  for k = 1:54
    netV(4 * (k - 1) + (1:4), :) = rubik.model.netXY(k, :) + square;
  end
  rubik.net = patch('Parent', rubik.netAxes, 'Vertices', netV, ...
    'Faces', reshape(1:4 * 54, 4, 54)', 'FaceVertexCData', rubik.palette(rubik.colors, :), ...
    'FaceColor', 'flat', 'EdgeColor', 'none');
  axis(rubik.netAxes, 'equal');
  axis(rubik.netAxes, 'off');
  % Rows grow downwards on the net.
  set(rubik.netAxes, 'XLim', [-0.2 12.2], 'YLim', [-0.2 9.2], 'YDir', 'reverse');
  disableDefaultInteractivity(rubik.netAxes);
  set(panel, 'Color', 'none');
  set(rubik.figure, 'Color', background);
end
%=============================================================================
function rubik = rubikCreateControls(rubik)
  background = rubik.background;
  labels = {'Scramble', 'Solve', 'Step', 'Edit'};
  names = {'scramble', 'solve', 'step', 'edit'};
  for b = 1:numel(names)
    rubik.buttons.(names{b}) = uicontrol('Parent', rubik.figure, 'Style', 'pushbutton', ...
      'String', labels{b}, 'FontSize', 11, 'FontWeight', 'bold', 'Units', 'normalized', ...
      'BackgroundColor', [0.15 0.18 0.26], 'ForegroundColor', [0.92 0.95 1.00], ...
      'Position', [0.02 + (b - 1) * 0.088, 0.025, 0.08, 0.05], 'UserData', false, ...
      'Callback', @(src, evt) set(src, 'UserData', true));
  end
  uicontrol('Parent', rubik.figure, 'Style', 'text', 'String', 'Speed', ...
    'FontSize', 11, 'Units', 'normalized', 'Position', [0.372 0.033 0.055 0.035], ...
    'BackgroundColor', background, 'ForegroundColor', [0.62 0.68 0.80], ...
    'HorizontalAlignment', 'right');
  rubik.speedSlider = uicontrol('Parent', rubik.figure, 'Style', 'slider', ...
    'Min', 0.4, 'Max', 3, 'Value', 1, 'SliderStep', [0.05 0.2], ...
    'Units', 'normalized', 'Position', [0.435 0.036 0.17 0.03]);
  % The editor palette is shown only while the editor is open.
  rubik = rubiks_cube_editor(rubik, 'create');
  % A click on the net is stored on its axes and painted at the next poll; a
  % drag on the cube is stored on the cube axes and turns the camera.
  netAxes = rubik.netAxes;
  cubeAxes = rubik.axes;
  set(rubik.figure, 'WindowButtonDownFcn', @(src, evt) rubikMouseDown(src, netAxes, cubeAxes), ...
    'WindowButtonMotionFcn', @(src, evt) rubikMouseMove(src, cubeAxes), ...
    'WindowButtonUpFcn', @(src, evt) rubikMouseUp(cubeAxes));
end
%=============================================================================
function rubikMouseDown(figureHandle, netAxes, cubeAxes)
  point = get(netAxes, 'CurrentPoint');
  if size(point, 1) >= 1 && size(point, 2) >= 2
    erase = strcmp(get(figureHandle, 'SelectionType'), 'alt');
    set(netAxes, 'UserData', [point(1, 1), point(1, 2), erase]);
  end
  if rubikPointerInAxes(figureHandle, cubeAxes)
    drag = struct('active', true, 'last', get(figureHandle, 'CurrentPoint'), 'delta', [0 0]);
    set(cubeAxes, 'UserData', drag);
  end
end
%=============================================================================
function rubikMouseMove(figureHandle, cubeAxes)
  % Pointer motion since the last frame, in figure pixels.
  drag = get(cubeAxes, 'UserData');
  if isstruct(drag) && drag.active
    point = get(figureHandle, 'CurrentPoint');
    drag.delta = drag.delta + point(1:2) - drag.last(1:2);
    drag.last = point;
    set(cubeAxes, 'UserData', drag);
  end
end
%=============================================================================
function rubikMouseUp(cubeAxes)
  drag = get(cubeAxes, 'UserData');
  if isstruct(drag)
    drag.active = false;
    set(cubeAxes, 'UserData', drag);
  end
end
%=============================================================================
function inside = rubikPointerInAxes(figureHandle, axesHandle)
  point = get(figureHandle, 'CurrentPoint');
  figurePosition = get(figureHandle, 'Position');
  box = get(axesHandle, 'Position') .* figurePosition([3 4 3 4]);
  inside = point(1) >= box(1) && point(1) <= box(1) + box(3) && ...
    point(2) >= box(2) && point(2) <= box(2) + box(4);
end
%=============================================================================
function rubik = rubikCreateSound(rubik, enabled)
  rubik.sound.enabled = enabled && exist('audioplayer', 'builtin') ~= 0;
  rubik.sound.rate = 22050;
  rubik.sound.player = [];
  rate = rubik.sound.rate;
  % A short wooden click per turn, pitched by face.
  t = (0:round(0.045 * rate) - 1)' / rate;
  rubik.sound.clicks = cell(1, 6);
  for face = 1:6
    pitch = 420 * 2 ^ ((face - 1) / 6);
    body = sin(2 * pi * pitch * t) + 0.5 * sin(2 * pi * 2.7 * pitch * t);
    rubik.sound.clicks{face} = 0.22 * body .* exp(-t * 110);
  end
  % A bright bell arpeggio for the finale.
  t = (0:round(1.6 * rate) - 1)' / rate;
  chime = zeros(size(t));
  notes = [72 76 79 84 88];
  for n = 1:numel(notes)
    start = 0.11 * (n - 1);
    local = max(t - start, 0);
    pitch = 440 * 2 ^ ((notes(n) - 69) / 12);
    voice = sin(2 * pi * pitch * local) + 0.35 * sin(2 * pi * 2.76 * pitch * local);
    chime = chime + (t >= start) .* voice .* exp(-local * 3.2);
  end
  rubik.sound.chime = 0.18 * chime;
end
%=============================================================================
function rubik = rubikPlaySound(rubik, sample)
  if ~rubik.sound.enabled
    return
  end
  try
    rubik.sound.player = audioplayer(sample, rubik.sound.rate);
    play(rubik.sound.player);
  catch
    rubik.sound.enabled = false;
  end
end
%=============================================================================
function rubik = rubikIntro(rubik)
  % The cubies fall from above and lock together, bottom layer first.
  geom = rubik.geom;
  count = size(geom.cubies, 1);
  [~, order] = sortrows([geom.cubies(:, 3), rand(count, 1)]);
  delay = zeros(1, count);
  delay(order) = 1.1 * (0:count - 1) / (count - 1);
  startShift = geom.cubies * 1.6 + [zeros(count, 2), 7 + 3 * delay'];
  spinAxis = randn(count, 3);
  spinAxis = spinAxis ./ sqrt(sum(spinAxis .^ 2, 2));
  spinAngle = (1.5 + rand(count, 1)) * pi;
  rubik.camera.distance = 24;
  rubik.camera.targetDistance = 15.5;
  rubik.camera.spin = 22;
  rubik = rubikSetBanner(rubik, 'Cube solver', [0.95 0.97 1.00], 3.2);
  frames = rubikFrames(rubik, 2.2);
  for f = 1:frames
    if rubik.closed
      return
    end
    time = 2.2 * f / frames;
    rotations = repmat(eye(3), [1 1 count]);
    shifts = zeros(count, 3);
    for c = 1:count
      local = min(max((time - delay(c)) / 0.8, 0), 1);
      if rubik.timeScale <= 0
        local = 1;
      end
      eased = rubikEaseOutBack(local);
      R = rubikRotation(spinAxis(c, :), (1 - eased) * spinAngle(c));
      centre = geom.cubies(c, :);
      rotations(:, :, c) = R;
      shifts(c, :) = centre - centre * R' + (1 - eased) * startShift(c, :);
    end
    rubikApplyPose(rubik, rotations, shifts);
    rubik = rubikTick(rubik);
  end
  rubik.camera.spin = 6;
  rubikApplyPose(rubik, repmat(eye(3), [1 1 count]), zeros(count, 3));
end
%=============================================================================
function rubik = rubikScramble(rubik, scrambleLength)
  model = rubik.model;
  moves = zeros(1, scrambleLength);
  lastFace = 0;
  for k = 1:scrambleLength
    face = randi(6);
    while face == lastFace || face == mod(lastFace + 2, 6) + 1 && rand() < 0.5
      face = randi(6);
    end
    lastFace = face;
    moves(k) = 3 * (face - 1) + randi(3);
  end
  rubik.plan = [];
  rubik = rubikSetBanner(rubik, 'Scrambling', [0.62 0.70 0.86], 2.0);
  set(rubik.stageCounter, 'String', 'SCRAMBLE', 'Color', [0.62 0.70 0.86]);
  set(rubik.stageName, 'String', sprintf('%d random turns', scrambleLength));
  rubikShowSegments(rubik, 0, 0);
  rubik.camera.targetElevation = 26;
  rubik.camera.targetTilt = 0;
  rubik.camera.spin = 70;
  names = model.moveNames(moves);
  for k = 1:numel(moves)
    if rubik.closed
      return
    end
    rubikShowSequence(rubik, names, k);
    set(rubik.moveCount, 'String', sprintf('%d', k));
    set(rubik.moveCaption, 'String', sprintf('scramble turns out of %d', numel(moves)), ...
      'Color', [0.55 0.61 0.73]);
    rubik = rubikTurn(rubik, moves(k), 0.085);
  end
  rubik.camera.spin = 6;
  set(rubik.stageName, 'String', 'Scrambled');
  rubik = rubikPoll(rubik);
end
%=============================================================================
function rubik = rubikStartSolve(rubik, stepMode)
  % Keep a plan in progress, otherwise solve the current cube.
  if ~isempty(rubik.plan) && rubik.plan.next <= numel(rubik.plan.moves)
    rubik.plan.stepMode = stepMode;
    return
  end
  if rubik.closed
    return
  end
  rubik.plan = [];
  if isequal(rubik.colors, rubik.model.stickerFace)
    rubik = rubikSetBanner(rubik, 'Already solved - press Scramble', [0.62 0.70 0.86], 2.5);
    return
  end
  % A painted cube that cannot be solved goes back to the editor, with why.
  if any(rubik.colors == rubik.blank)
    rubik = rubikEnterEditor(rubik);
    rubik = rubikSetBanner(rubik, 'Paint every sticker first', [1.00 0.45 0.45], 3.5);
    return
  end
  clock = tic();
  try
    solution = rubiks_cube_solve(rubik.model, rubik.colors);
  catch
    rubik = rubikEnterEditor(rubik);
    rubik = rubikSetBanner(rubik, 'This cube cannot be solved', [1.00 0.45 0.45], 3.5);
    return
  end
  elapsed = toc(clock);
  plan = solution;
  plan.next = 1;
  plan.stage = 0;
  plan.stepMode = stepMode;
  plan.names = rubik.model.moveNames(solution.moves);
  plan.caption = sprintf('%d before cancelling - found in %.0f ms', ...
    solution.rawCount, 1000 * elapsed);
  rubik.plan = plan;
  set(rubik.moveCount, 'String', sprintf('0 / %d', numel(plan.moves)));
  set(rubik.moveCaption, 'String', ['moves  -  ', plan.caption], 'Color', [0.55 0.61 0.73]);
  rubikShowSequence(rubik, plan.names, 1);
  rubik = rubikSetBanner(rubik, sprintf('Solving in %d moves', numel(plan.moves)), ...
    [0.95 0.97 1.00], 1.6);
end
%=============================================================================
function rubik = rubikPlayPlan(rubik, stepOnce)
  % Play the solution; in step mode play one move per call.
  while ~rubik.closed && ~isempty(rubik.plan) && rubik.plan.next <= numel(rubik.plan.moves)
    plan = rubik.plan;
    k = plan.next;
    stage = plan.phases(k);
    if stage ~= plan.stage
      rubik = rubikEnterStage(rubik, stage);
      plan.stage = stage;
    end
    rubikShowSequence(rubik, plan.names, k);
    stageMoves = find(plan.phases == stage);
    rubikShowSegments(rubik, stage, (nnz(stageMoves < k) + 1) / numel(stageMoves));
    set(rubik.moveCount, 'String', sprintf('%d / %d', k, numel(plan.moves)));
    speed = get(rubik.speedSlider, 'Value');
    plan.next = k + 1;
    rubik.plan = plan;
    rubik = rubikTurn(rubik, plan.moves(k), 0.20 / speed);
    rubik = rubikHold(rubik, 0.04 / speed);
    if stepOnce || ~isempty(rubik.request)
      break
    end
  end
  if ~rubik.closed && ~isempty(rubik.plan) && rubik.plan.next > numel(rubik.plan.moves)
    rubik.plan = [];
    rubik = rubikFinale(rubik);
  end
end
%=============================================================================
function rubik = rubikEnterStage(rubik, stage)
  color = rubik.stageColors(stage, :);
  name = rubik.plan.phaseNames{stage};
  set(rubik.stageCounter, 'String', sprintf('STAGE %d / 7', stage), 'Color', color);
  set(rubik.stageName, 'String', name);
  set(rubik.tokenMarker, 'FaceColor', color, 'Visible', 'on');
  rubik = rubikSetBanner(rubik, name, color, 1.8);
  % Look from below while the white layer is built, from above afterwards.
  elevations = [-34 -30 8 36 38 34 30];
  rubik.camera.targetElevation = elevations(stage);
  rubik.camera.targetTilt = 0;
  rubik.camera.spin = 7;
end
%=============================================================================
function rubik = rubikFinale(rubik)
  % Burst the cube apart in a spin, rain confetti, and lock it back.
  count = size(rubik.geom.cubies, 1);
  rubikShowSegments(rubik, 8, 1);
  set(rubik.stageCounter, 'String', 'SOLVED', 'Color', [1.00 0.84 0.30]);
  set(rubik.stageName, 'String', 'All seven stages done');
  set(rubik.tokenMarker, 'Visible', 'off');
  rubik = rubikSetBanner(rubik, 'SOLVED!', [1.00 0.84 0.30], 4.0);
  rubik = rubikPlaySound(rubik, rubik.sound.chime);
  rubik.camera.targetElevation = 24;
  rubik.camera.targetTilt = 0;
  particleCount = 210;
  position = 0.9 * (rand(particleCount, 3) - 0.5);
  velocity = randn(particleCount, 3);
  velocity = 6.5 * velocity ./ sqrt(sum(velocity .^ 2, 2)) + [0 0 4];
  particleColor = randi(6, particleCount, 1);
  wobbleAxis = randn(count, 3);
  wobbleAxis = wobbleAxis ./ sqrt(sum(wobbleAxis .^ 2, 2));
  duration = 2.6;
  frames = rubikFrames(rubik, duration);
  dt = duration / frames;
  for f = 1:frames
    if rubik.closed
      return
    end
    t = f / frames;
    burst = 1.15 * sin(pi * t) ^ 2;
    spin = rubikRotation([0 0 1], 2 * pi * (3 * t ^ 2 - 2 * t ^ 3));
    rotations = zeros(3, 3, count);
    shifts = zeros(count, 3);
    for c = 1:count
      centre = rubik.geom.cubies(c, :);
      R = rubikRotation(wobbleAxis(c, :), 0.9 * sin(pi * t) ^ 2);
      shift = centre - centre * R' + burst * centre;
      rotations(:, :, c) = spin * R;
      shifts(c, :) = shift * spin';
    end
    rubikApplyPose(rubik, rotations, shifts);
    velocity(:, 3) = velocity(:, 3) - 7.5 * dt;
    position = position + velocity * dt;
    for c = 1:6
      mine = particleColor == c;
      set(rubik.confetti(c), 'XData', position(mine, 1), 'YData', position(mine, 2), ...
        'ZData', position(mine, 3));
    end
    rubik = rubikTick(rubik);
  end
  for c = 1:6
    set(rubik.confetti(c), 'XData', NaN, 'YData', NaN, 'ZData', NaN);
  end
  rubikApplyPose(rubik, repmat(eye(3), [1 1 count]), zeros(count, 3));
end
%=============================================================================
function rubik = rubikTurn(rubik, move, duration)
  % Turn one layer: rotate its cubies, then hand the result to the colours.
  model = rubik.model;
  face = model.moveFace(move);
  normal = model.normals(face, :);
  angle = model.moveAngle(move) * pi / 180;
  turnDuration = duration * (1 + 0.45 * (model.moveTurn(move) == 2));
  inLayer = rubik.geom.cubies * normal' > 0.5;
  layerStickers = find(model.stickerPos * normal' > 0.5);
  rubikShowColors(rubik, layerStickers);
  count = size(rubik.geom.cubies, 1);
  rotations = repmat(eye(3), [1 1 count]);
  frames = rubikFrames(rubik, turnDuration);
  for f = 1:frames
    if rubik.closed
      return
    end
    t = f / frames;
    eased = t * t * (3 - 2 * t);
    R = rubikRotation(normal, angle * eased);
    rotations(:, :, inLayer) = repmat(R, [1 1 nnz(inLayer)]);
    rubikApplyPose(rubik, rotations, zeros(count, 3));
    rubik = rubikTick(rubik);
  end
  if rubik.closed
    return
  end
  rubik.colors = rubik.colors(model.movePerm(move, :));
  rubikApplyPose(rubik, repmat(eye(3), [1 1 count]), zeros(count, 3));
  rubikShowColors(rubik, []);
  rubik = rubikPlaySound(rubik, rubik.sound.clicks{face});
  rubik = rubikPoll(rubik);
end
%=============================================================================
function rubik = rubikHold(rubik, duration)
  if rubik.timeScale <= 0
    rubik = rubikPoll(rubik);
    return
  end
  frames = rubikFrames(rubik, duration);
  for f = 1:frames
    if rubik.closed || ~isempty(rubik.request)
      return
    end
    rubik = rubikTick(rubik);
    rubik = rubikPoll(rubik);
  end
end
%=============================================================================
function rubik = rubikPoll(rubik)
  if rubik.closed || ~isgraphics(rubik.figure)
    rubik.closed = true;
    return
  end
  names = fieldnames(rubik.buttons);
  for b = 1:numel(names)
    button = rubik.buttons.(names{b});
    if isequal(get(button, 'UserData'), true)
      set(button, 'UserData', false);
      rubik.request = names{b};
    end
  end
  [rubik, painted] = rubiks_cube_editor(rubik, 'poll');
  if painted > 0
    rubik = rubikPlaySound(rubik, rubik.sound.clicks{min(painted, 6)});
  end
end
%=============================================================================
function rubik = rubikEnterEditor(rubik)
  rubik = rubiks_cube_editor(rubik, 'enter');
  rubikShowSegments(rubik, 0, 0);
  rubik = rubikSetBanner(rubik, 'Pick a colour, click the net', [0.62 0.70 0.86], 3.5);
end
%=============================================================================
function rubik = rubikTick(rubik)
  % Advance the camera and the banner, draw, and keep a steady frame rate.
  if rubik.closed || ~isgraphics(rubik.figure)
    rubik.closed = true;
    return
  end
  rubik = rubikApplyDrag(rubik);
  rubik = rubikUpdateCamera(rubik);
  rubik = rubikUpdateBanner(rubik);
  drawnow();
  if rubik.timeScale > 0
    remaining = rubik.frameDuration - toc(rubik.frameClock);
    if remaining > 0.002
      pause(remaining - 0.001);
    end
  end
  rubik.frameClock = tic();
  % The window may have been closed while drawing or waiting.
  rubik.closed = ~isgraphics(rubik.figure);
end
%=============================================================================
function rubik = rubikApplyDrag(rubik)
  % A horizontal drag turns the cube about its vertical axis, a vertical drag
  % tilts it.
  drag = get(rubik.axes, 'UserData');
  if ~isstruct(drag)
    return
  end
  rubik.camera.dragging = drag.active;
  if any(drag.delta ~= 0)
    rubik.camera.azimuth = rubik.camera.azimuth - 0.4 * drag.delta(1);
    tilt = rubik.camera.tilt - 0.4 * drag.delta(2);
    tilt = min(max(tilt, -85 - rubik.camera.elevation), 85 - rubik.camera.elevation);
    rubik.camera.tilt = tilt;
    rubik.camera.targetTilt = tilt;
    drag.delta = [0 0];
    set(rubik.axes, 'UserData', drag);
  end
  if ~drag.active
    set(rubik.axes, 'UserData', []);
  end
end
%=============================================================================
function rubik = rubikUpdateCamera(rubik)
  camera = rubik.camera;
  dt = rubik.frameDuration;
  % The cube stops spinning while the user holds it.
  if ~camera.dragging
    camera.azimuth = camera.azimuth + camera.spin * dt;
  end
  camera.elevation = camera.elevation + (camera.targetElevation - camera.elevation) * min(1, 2.2 * dt);
  camera.distance = camera.distance + (camera.targetDistance - camera.distance) * min(1, 2.5 * dt);
  camera.tilt = camera.tilt + (camera.targetTilt - camera.tilt) * min(1, 1.6 * dt);
  if rubik.timeScale <= 0
    camera.elevation = camera.targetElevation;
    camera.distance = camera.targetDistance;
    camera.tilt = camera.targetTilt;
  end
  rubik.camera = camera;
  elevation = min(max(camera.elevation + camera.tilt, -85), 85);
  direction = [sind(camera.azimuth) * cosd(elevation), ...
    -cosd(camera.azimuth) * cosd(elevation), sind(elevation)];
  set(rubik.axes, 'CameraPosition', camera.distance * direction);
end
%=============================================================================
function rubik = rubikSetBanner(rubik, message, color, lifetime)
  set(rubik.banner, 'String', message, 'Color', color);
  rubik.bannerColor = color;
  rubik.bannerLife = lifetime;
  rubik.bannerAge = 0;
end
%=============================================================================
function rubik = rubikUpdateBanner(rubik)
  % Fade the banner in quickly and out slowly.
  if rubik.bannerLife <= 0
    return
  end
  rubik.bannerAge = rubik.bannerAge + rubik.frameDuration;
  age = rubik.bannerAge;
  level = min(1, age / 0.25) * min(1, max(0, (rubik.bannerLife - age) / 0.8));
  set(rubik.banner, 'Color', rubik.background + level * (rubik.bannerColor - rubik.background));
  if age >= rubik.bannerLife
    rubik.bannerLife = 0;
    set(rubik.banner, 'String', '');
  end
end
%=============================================================================
function rubikShowColors(rubik, highlighted)
  % Stickers of the turning layer glow slightly, on the cube and on the net.
  colors = rubik.palette(rubik.colors, :);
  colors(highlighted, :) = colors(highlighted, :) + 0.35 * (1 - colors(highlighted, :));
  set(rubik.stickers, 'FaceVertexCData', colors);
  netColors = rubik.palette(rubik.colors, :);
  if ~isempty(highlighted)
    netColors = 0.55 * netColors + 0.45 * rubik.background;
    netColors(highlighted, :) = colors(highlighted, :);
  end
  set(rubik.net, 'FaceVertexCData', netColors);
end
%=============================================================================
function rubikShowSequence(rubik, names, current)
  for slot = 1:9
    k = current + slot - 5;
    if k < 1 || k > numel(names)
      set(rubik.tokens(slot), 'String', '');
      continue
    end
    if slot < 5
      set(rubik.tokens(slot), 'String', names{k}, 'FontSize', 13, 'Color', [0.34 0.38 0.47]);
    elseif slot == 5
      set(rubik.tokens(slot), 'String', names{k}, 'FontSize', 21, 'Color', [1.00 0.84 0.30]);
    else
      set(rubik.tokens(slot), 'String', names{k}, 'FontSize', 13, 'Color', [0.80 0.85 0.94]);
    end
  end
end
%=============================================================================
function rubikShowSegments(rubik, stage, fraction)
  % Stages before the current one are full, the current one partly.
  for s = 1:7
    if s < stage
      filled = 1;
    elseif s == stage
      filled = fraction;
    else
      filled = 0;
    end
    x0 = rubik.segmentX(s, 1);
    width = filled * rubik.segmentX(s, 2);
    color = rubik.stageColors(s, :);
    if stage > 7
      color = [1.00 0.84 0.30];
    end
    set(rubik.segmentFill(s), 'XData', x0 + [0 width width 0], 'FaceColor', color, ...
      'Visible', rubikOnOff(width > 0));
  end
end
%=============================================================================
function rubikApplyPose(rubik, rotations, shifts)
  % Move every cubie by its own rotation (about the cube centre) and shift.
  bodyV = rubik.geom.bodyV0;
  stickerV = rubik.geom.stickerV0;
  for c = 1:size(rubik.geom.cubies, 1)
    R = rotations(:, :, c);
    rows = rubik.geom.bodyIndex{c};
    bodyV(rows, :) = bodyV(rows, :) * R' + shifts(c, :);
    rows = rubik.geom.stickerIndex{c};
    stickerV(rows, :) = stickerV(rows, :) * R' + shifts(c, :);
  end
  set(rubik.body, 'Vertices', bodyV);
  set(rubik.stickers, 'Vertices', stickerV);
end
%=============================================================================
function state = rubikOnOff(flag)
  if flag
    state = 'on';
  else
    state = 'off';
  end
end
%=============================================================================
function frames = rubikFrames(rubik, duration)
  frames = max(1, round(duration * rubik.timeScale / rubik.frameDuration));
end
%=============================================================================
function value = rubikEaseOutBack(t)
  overshoot = 1.70158;
  value = 1 + (overshoot + 1) * (t - 1) ^ 3 + overshoot * (t - 1) ^ 2;
end
%=============================================================================
function R = rubikRotation(axisVector, angle)
  n = axisVector(:);
  skew = [0 -n(3) n(2); n(3) 0 -n(1); -n(2) n(1) 0];
  R = cos(angle) * eye(3) + sin(angle) * skew + (1 - cos(angle)) * (n * n');
end
%=============================================================================
