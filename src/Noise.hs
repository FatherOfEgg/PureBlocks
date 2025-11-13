module Noise (noise2D, noise3D)
where

import Numeric.Noise.Perlin

perlinSeed, perlinOctaves :: Int
perlinSeed = 1
perlinOctaves = 5

perlinScale, perlinPersistence :: Double
perlinScale = 0.05
perlinPersistence = 0.5

perlinNoise :: Perlin
perlinNoise = perlin perlinSeed perlinOctaves perlinScale perlinPersistence

noise2D :: Double -> Double -> Double
noise2D x y = noiseValue perlinNoise (x, y, 0)

noise3D :: Double -> Double -> Double -> Double
noise3D x y z = noiseValue perlinNoise (x, y, z)
