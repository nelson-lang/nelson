%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--SEQUENTIAL TEST REQUIRED-->
%=============================================================================
% Each pool worker draws from a random stream of its own: 'threefry' of seed 0,
% stream 2k for worker k among 2^32 streams. The client stream is never used.
%=============================================================================
% the test runner starts with one thread: the pool needs several workers before it is created
nbWorkers = 4;
previousThreads = maxNumCompThreads(nbWorkers);
threadsCleanup = onCleanup(@() maxNumCompThreads(previousThreads)); %#ok<NLS0004>
pool = backgroundPool();
asserts.isequal(pool.NumWorkers, nbWorkers);
%=============================================================================
LF = char(10);
functionsDirectory = tempname();
mkdir(functionsDirectory);
directoryCleanup = onCleanup(@() rmdir(functionsDirectory, 's')); %#ok<NLS0004>
filewrite(fullfile(functionsDirectory, 'worker_stream_values.m'), [strjoin({ ...
  'function [idx, info, u, n] = worker_stream_values()', ...
  '  rng(''default'');', ...
  '  s = RandStream.getGlobalStream();', ...
  '  idx = s.StreamIndex;', ...
  '  info = {s.Type, double(s.Seed), s.NumStreams, s.Substream, s.NormalTransform};', ...
  '  u = rand(1, 3);', ...
  '  n = randn(1, 2);', ...
  'end'}, LF), LF]);
filewrite(fullfile(functionsDirectory, 'worker_rng_modes.m'), [strjoin({ ...
  'function out = worker_rng_modes()', ...
  '  idx = RandStream.getGlobalStream().StreamIndex;', ...
  '  rng(5);', ...
  '  s = RandStream.getGlobalStream();', ...
  '  out{1} = {s.Type, double(s.Seed), s.NumStreams, s.StreamIndex};', ...
  '  rng(7, ''philox'');', ...
  '  s = RandStream.getGlobalStream();', ...
  '  out{2} = {s.Type, double(s.Seed), s.NumStreams, s.StreamIndex};', ...
  '  rng(''default'');', ...
  '  s = RandStream.getGlobalStream();', ...
  '  out{3} = {s.Type, double(s.Seed), s.NumStreams, s.StreamIndex == idx};', ...
  'end'}, LF), LF]);
addpath(functionsDirectory);
pathCleanup = onCleanup(@() rmpath(functionsDirectory)); %#ok<NLS0004>
%=============================================================================
% first values of streams 2, 4, 6 and 8 (rand, then randn by inversion)
REF_U = {hex2num({'3fc143078f83c05b', '3fe5948fafb19fb3', '3fedc3ab224c3048'})', ...
  hex2num({'3fe46d549174ccf0', '3fe09f703cf3b3dc', '3fc1e453a9fdf267'})', ...
  hex2num({'3fef22d2f23b54d8', '3fe6bbe40b6445fb', '3fd7213c3f104dc3'})', ...
  hex2num({'3fd4be59ba9a607f', '3f800f394ff06bbf', '3fee0692a621c036'})'};
REF_N = {hex2num({'3fb54e662ab3d4c3', 'bff3356bb21b5f91'})', ...
  hex2num({'3fd8cfbf60e523a4', 'bfe09cc09ae49abe'})', ...
  hex2num({'bfe1642d773f4653', 'bff0300b32caf523'})', ...
  hex2num({'3ff8e2ea767fb780', 'bfdd5f7af0f3044b'})'};
% the workers load the RandStream class at the same time
streamTasks = cell(1, 2 * nbWorkers);
for t = 1:2 * nbWorkers
  streamTasks{t} = parfeval(pool, @worker_stream_values, 4);
end
for t = 1:2 * nbWorkers
  [idx, info, u, n] = fetchOutputs(streamTasks{t});
  asserts.istrue(any(idx == 2:2:2 * nbWorkers));
  asserts.isequal(info, {'Threefry4x64_20', 0, 2^32, 1, 'Inversion'});
  asserts.isequal(u, REF_U{idx / 2});
  asserts.isapprox(n, REF_N{idx / 2}, 1e-14, 1e-14);
end
%=============================================================================
% the client stream does not move while the workers draw
rng(1, 'twister');
REF = rand(1, 3);
rng(1, 'twister');
for w = 1:nbWorkers
  F(w) = parfeval(pool, @rand, 1, 1, 1e5); %#ok<NLS0039>
end
R = rand(1, 3);
W = fetchOutputs(F);
asserts.isequal(R, REF);
% each worker has its own stream: no value is drawn twice
asserts.isequal(numel(unique(W(:))), numel(W));
% the client generator does not reach the workers
f = parfeval(pool, @rng, 1);
s = fetchOutputs(f);
asserts.isequal(s.Type, 'threefry');
asserts.isequal(double(s.Seed), 0);
%=============================================================================
% rng in a task: a seed keeps the generator on one stream, 'default' goes back
% to the worker stream
f = parfeval(pool, @worker_rng_modes, 1);
R = fetchOutputs(f);
asserts.isequal(R{1}, {'Threefry4x64_20', 5, 1, 1});
asserts.isequal(R{2}, {'philox4x32_10', 7, 1, 1});
asserts.isequal(R{3}, {'Threefry4x64_20', 0, 2^32, true});
%=============================================================================
clear pathCleanup
clear directoryCleanup
clear threadsCleanup
%=============================================================================
