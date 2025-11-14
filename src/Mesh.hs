{-# LANGUAGE RecordWildCards #-}

module Mesh
    ( meshChunkCulled
    ) where

import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as UV
import Data.Word (Word16, Word8)
import Debug.Trace (trace)
import Linear (V2 (..), V3 (..))
import Raylib.Core
import Raylib.Core.Models
import Raylib.Types.Core.Models

voxelSize :: Float
voxelSize = 0.1

faceVertices :: [V3 Float]
faceVertices =
    [ V3 0 0 0
    , V3 1 0 0
    , V3 1 1 0
    , V3 0 1 0
    , V3 0 0 1
    , V3 1 0 1
    , V3 1 1 1
    , V3 0 1 1
    ]

-- helper
makeMesh :: V.Vector (V3 Float) -> V.Vector (V3 Float) -> V.Vector (V2 Float) -> UV.Vector Word16 -> IO Mesh
makeMesh vertices normals texcoords indices = do
    let meshData = Mesh {
        mesh'vertexCount = V.length vertices
        , mesh'triangleCount = UV.length indices `div` 3
        , mesh'vertices = V.toList vertices
        , mesh'normals = V.toList normals
        , mesh'texcoords = V.toList texcoords
        , mesh'texcoords2 = Nothing
        , mesh'tangents = Nothing
        , mesh'colors = Nothing
        , mesh'indices = Just (UV.toList indices)
        , mesh'animVertices = Nothing
        , mesh'animNormals = Nothing
        , mesh'boneIds = Nothing
        , mesh'boneWeights = Nothing
        , mesh'boneMatrices = Nothing
        , mesh'boneCount = 0
        , mesh'vaoId = 0
        , mesh'vboId = Nothing
        }

    uploadedMesh <- uploadMesh meshData False

    return uploadedMesh


meshChunkCulled :: [(V3 Int, Word8)] -> IO Mesh
meshChunkCulled voxels =
    let mesh = makeMesh verts norms texs idxs
     in {- trace (show mesh) -} mesh
  where
    (vertsList, normsList, texsList, idxList, off) =
        foldl buildVoxel ([], [], [], [], 0) voxels

    buildVoxel (vs, ns, ts, is, off) (V3 x y z, v)
        | v == 0 = (vs, ns, ts, is, off)
        | otherwise =
            let px = fromIntegral x * voxelSize
                py = fromIntegral y * voxelSize
                pz = fromIntegral z * voxelSize
                cubeVerts =
                    [ V3 px py pz
                    , V3 (px + voxelSize) py pz
                    , V3 (px + voxelSize) (py + voxelSize) pz
                    , V3 px (py + voxelSize) pz
                    , V3 px py (pz + voxelSize)
                    , V3 (px + voxelSize) py (pz + voxelSize)
                    , V3 (px + voxelSize) (py + voxelSize) (pz + voxelSize)
                    , V3 px (py + voxelSize) (pz + voxelSize)
                    ]
                cubeNorms =
                    concat
                        [ replicate 4 (V3 0 0 (-1))
                        , replicate 4 (V3 0 0 1)
                        , replicate 4 (V3 (-1) 0 0)
                        , replicate 4 (V3 1 0 0)
                        , replicate 4 (V3 0 1 0)
                        , replicate 4 (V3 0 (-1) 0)
                        ]
                cubeTexs = replicate 24 (V2 0 0)
                cubeIndices =
                    UV.fromList
                        [ off
                        , off + 1
                        , off + 2
                        , off + 2
                        , off + 3
                        , off
                        , off + 4
                        , off + 5
                        , off + 6
                        , off + 6
                        , off + 7
                        , off + 4
                        , off
                        , off + 4
                        , off + 7
                        , off + 7
                        , off + 3
                        , off
                        , off + 1
                        , off + 5
                        , off + 6
                        , off + 6
                        , off + 2
                        , off + 1
                        , off + 3
                        , off + 2
                        , off + 6
                        , off + 6
                        , off + 7
                        , off + 3
                        , off
                        , off + 1
                        , off + 5
                        , off + 5
                        , off + 4
                        , off
                        ]
             in (vs ++ cubeVerts, ns ++ cubeNorms, ts ++ cubeTexs, is ++ UV.toList cubeIndices, off + 8)

    verts = V.fromList vertsList
    norms = V.fromList normsList
    texs = V.fromList texsList
    idxs = UV.fromList idxList
