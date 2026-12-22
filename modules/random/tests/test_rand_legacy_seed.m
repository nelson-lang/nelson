%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
saved = rng();
restore = onCleanup(@() rng(saved));
%=============================================================================
% A seed or a restored state gives the same values again.
cases = {@rand, 'state'; @rand, 'seed'; @rand, 'twister'; @randn, 'state'; @randn, 'seed'};
for k = 1:size(cases, 1)
  f = cases{k, 1};
  option = cases{k, 2};
  f(option, 3);
  expected = f(2, 3);
  f(option, 3);
  asserts.isequal(f(2, 3), expected);
  state = f(option);
  expected = f(1, 40);
  f(option, state);
  asserts.isequal(f(1, 40), expected);
end
%=============================================================================
% Known first values.
rand('state', 0);
asserts.isapprox(rand(1, 3), [0.95012928514717543, 0.23113851357428783, 0.60684258354178655], 1e-15);
randn('state', 0);
expected = [-0.43256481152822068, -1.665584378238097, 0.12533230647483068];
asserts.isapprox(randn(1, 3), expected, 1e-14);
rand('seed', 0);
asserts.isapprox(rand(1, 3), [0.21895918632809036, 0.047044616214486128, 0.67886471686831895], 1e-15);
randn('seed', 0);
expected = [1.1649535105006568, 0.62683908263243138, 0.075080154677682892];
asserts.isapprox(randn(1, 3), expected, 1e-14);
rand('twister', 0);
asserts.isapprox(rand(1, 3), [0.548813503927325, 0.715189366372419, 0.602763376071644], 1e-14);
% Sums over long sequences, which reach every branch of the normal generator.
rand('state', 0);
asserts.isapprox(sum(rand(1, 1e6)), 500384.22595530807, 1e-6);
randn('state', 0);
asserts.isapprox(sum(randn(1, 1e6)), 1764.7075433530258, 1e-6);
rand('seed', 0);
asserts.isapprox(sum(rand(1, 1e6)), 500030.38991039962, 1e-6);
%=============================================================================
% rand and randn have separate states.
for uniformOption = {'state', 'seed', 'twister'}
  for normalOption = {'state', 'seed'}
    rand(uniformOption{1}, 3);
    randn(normalOption{1}, 4);
    normalState = randn(normalOption{1});
    rand(1, 10);
    randi(10, 1, 3);
    randperm(5);
    rand(uniformOption{1}, 8);
    asserts.isequal(randn(normalOption{1}), normalState);
    uniformState = rand(uniformOption{1});
    randn(1, 10);
    randn(normalOption{1}, 9);
    asserts.isequal(rand(uniformOption{1}), uniformState);
  end
end
% randi and randperm use the rand state.
rand('state', 3);
u = rand(1, 5);
rand('state', 3);
asserts.isequal(randi(1000, 1, 5), floor(u * 1000) + 1);
rand('state', 3);
p = randperm(20);
rand('state', 3);
asserts.isequal(randperm(20), p);
% Single precision values are the rounded double precision values.
randn('state', 3);
x = randn(1, 5);
randn('state', 3);
asserts.isequal(randn(1, 5, 'single'), single(x));
%=============================================================================
% Selecting a method keeps the state of the other methods.
rand('state', 3);
state = rand('state');
rand('seed', 4);
rand(1, 3);
asserts.isequal(rand('state'), state);
% Reading a state changes neither the method nor the current generator.
rng('default');
s = rng();
rand('state');
randn('seed');
asserts.isequal(rng(), s);
asserts.isequal(size(rand('state')), [35, 1]);
asserts.isequal(size(rand('seed')), [1, 1]);
asserts.isequal(size(rand('twister')), [625, 1]);
asserts.isequal(size(randn('state')), [2, 1]);
%=============================================================================
% rng describes, saves and restores the older generators.
rand('state', 3);
randn('seed', 4);
s = rng();
asserts.isequal(s.Type, 'Legacy');
asserts.isequal(s.Seed, 'Not applicable');
asserts.isequal(size(s.State), [1, 6]);
asserts.isequal(s.State{1}, uint32([2; 1]));
expected = [rand(1, 3), randn(1, 3), randi(10, 1, 3)];
rng(s);
asserts.isequal([rand(1, 3), randn(1, 3), randi(10, 1, 3)], expected);
rng('default');
rng(s);
asserts.isequal(rng(), s);
asserts.isequal([rand(1, 3), randn(1, 3), randi(10, 1, 3)], expected);
previous = rng('default');
asserts.isequal(previous.Type, 'Legacy');
bad = s;
bad.State = {1};
asserts.throws('rng(bad)', _('Must contain generator settings captured previously.'));
%=============================================================================
% rng('default') and rng(seed, generator) return to the shared generator.
rng('default');
expected = [rand(1, 2), randn(1, 2)];
rand('state', 3);
rng('default');
asserts.isequal([rand(1, 2), randn(1, 2)], expected);
rng(7, 'twister');
expected = rand(1, 2);
randn('state', 3);
rng(7, 'twister');
asserts.isequal(rand(1, 2), expected);
rand('state', 3);
message = ['The generators set by rand or randn cannot be seeded by rng. ', ...
  'Use rng(''default'') or rng(seed, generator).'];
expected = _(message);
asserts.throws('rng(7)', expected);
asserts.throws('rng(''shuffle'')', expected);
%=============================================================================
% Special seeds.
for seed = [-1.5, NaN, Inf, 2^40]
  rand('seed', seed);
  asserts.isequal(rand('seed'), 2147418111);
  randn('state', seed);
  asserts.isequal(randn('state'), [362436069; 4294967295]);
end
rand('seed', -5);
asserts.isequal(rand('seed'), 2147450876);
rand('state', sum(100 * clock()));
rand("state", 7);
expected = rand();
rand('state', 7.9);
asserts.isequal(rand(), expected);
%=============================================================================
% Global stream.
rng('default');
rand('state', 3);
stream = RandStream.getGlobalStream();
asserts.isequal(stream.Type, 'legacy');
asserts.isequal(size(stream.State), [1, 6]);
expected = rand(1, 3);
rand('state', 3);
previous = RandStream.setGlobalStream(RandStream('mt19937ar', 'Seed', 1));
s = rng();
asserts.isequal(s.Type, 'twister');
RandStream.setGlobalStream(previous);
asserts.isequal(rand(1, 3), expected);
asserts.throws('reset(previous, 4)', _('The legacy stream cannot be reset with a seed.'));
rng('default');
stream = RandStream.getGlobalStream();
asserts.isequal(stream.Type, 'mt19937ar');
%=============================================================================
rand('state', 3);
state = rng();
expected = _('A scalar seed or a state returned by the same syntax expected.');
asserts.throws('rand(''state'', [1 2])', expected);
asserts.throws('rand(''state'', [])', expected);
asserts.throws('rand(''state'', int32(4))', expected);
asserts.throws('randn(''state'', ''a'')', expected);
asserts.throws('randn(''state'', [1; 2; 3])', expected);
asserts.throws('rand(''seed'', [1 2])', expected);
asserts.isequal(rng(), state);
%=============================================================================
