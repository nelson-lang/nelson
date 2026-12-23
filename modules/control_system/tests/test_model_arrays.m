%=============================================================================

% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================

% This file is part of Nelson.
%=============================================================================

% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================

% arrays of models
g = stack(1, tf(1, [1 1]), tf(2, [1 2]));
asserts.isequal(size(g), [1 1 2 1]);
[a, b] = size(g);
asserts.isequal([a, b], [1 1]);
asserts.isequal(nmodels(g), 2);
asserts.isequal(numel(g), 2);
asserts.isequal(ndims(g), 4);
asserts.isequal(g(:, :, 2).Numerator{1}, [0 2]);
asserts.isequal(g(1, 1, end).Denominator{1}, [1 2]);
asserts.isequal(dcgain(g), cat(3, 1, 1));
asserts.isequal(order(g), [1; 1]);
asserts.isequal(isstable(g), true);
asserts.isequal(isstable(stack(1, tf(1, [1 1]), tf(1, [1 -1])), 'elem'), [true; false]);
%=============================================================================
% assignment and deletion
g(:, :, 3) = tf(3, [1 3]);
asserts.isequal(size(g), [1 1 3 1]);
g(:, :, 1) = [];
asserts.isequal(size(g), [1 1 2 1]);
asserts.isequal(pole(g), cat(3, -2, -3));
g(1, 1, 1) = 5;
asserts.isequal(g(:, :, 1).Numerator{1}, 5);
g(1, 2, :) = 7;
asserts.isequal(size(g), [1 2 2 1]);
g = stack(1, tf(1), tf(2), tf(3));
g(1) = 5;
asserts.isequal(squeeze(dcgain(g)), [5; 2; 3]);
g(1, 1) = 4;
asserts.isequal(squeeze(dcgain(g)), [4; 4; 4]);
clear g
g(:, :, 1) = tf(1, [1 1]);
g(:, :, 2) = tf(2, [1 2]);
asserts.isequal(size(g), [1 1 2 1]);
%=============================================================================
% properties and data
s = stack(2, ss(-1, 1, 1, 0), ss(-2, 1, 1, 0));
asserts.isequal(size(s), [1 1 1 2]);
asserts.isequal(squeeze(s.A), [-1; -2]);
[A, B, C, D] = ssdata(s, 2);
asserts.isequal([A, B, C, D], [-2 1 1 0]);
s.SamplingGrid = struct('p', [10 20]);
asserts.isequal(s(:, :, 1, 2).SamplingGrid.p, 20);
%=============================================================================
% operations are done model by model
p = 2 * s + 1;
asserts.isequal(squeeze(dcgain(p)), [3; 2]);
asserts.isapprox(squeeze(pole(feedback(s, 1))), [-2; -3], 1e-12);
q = stack(1, tf(1), tf(2)) * stack(2, tf(1), tf(10), tf(100));
asserts.isequal(size(q), [1 1 2 3]);
asserts.isequal(dcgain(q(:, :, 2, 3)), 200);
%=============================================================================
% dimensions
r = reshape(q, 3, 2);
asserts.isequal(size(r), [1 1 3 2]);
r = permute(q, [2 1]);
asserts.isequal(size(r), [1 1 3 2]);
r = repsys(tf(1, [1 1]), [1 2 3 1]);
asserts.isequal(size(r), [1 2 3 1]);
%=============================================================================
% data with several pages
t = tf(cat(3, {1}, {2}), {[1 1]});
asserts.isequal(size(t), [1 1 2 1]);
t = ss(cat(3, -1, -2), 1, 1, 0);
asserts.isequal(squeeze(dcgain(t)), [1; 0.5]);
%=============================================================================
% errors
asserts.checkerror('stack(1, tf(1, [1 1]), tf(eye(2)))', _('All the models of an array must have the same number of inputs and outputs.'));
asserts.checkerror('stack(1, tf(1, [1 1]), tf(1, [1 1], 0.1))', _('All the models of an array must have the same sample time.'));
asserts.checkerror('stack(1, tf(1), tf(2)) + stack(1, tf(1), tf(2), tf(3))', _('The dimensions of the model arrays must agree.'));
%=============================================================================
asserts.checkerror("isprop(stack(1, tf(1), tf(2)), 'Notes')", _('Use two or more subscripts to index into MIMO models, as in the "sys(2,1)" command.'));
%=============================================================================
