module VectorMath
    ( vectorAdd
    , vectorSub
    , vectorScale
    , vectorLength
    , normalize
    , dot
    , cross
    ) where

import Raylib.Types

-- | Add two vectors
vectorAdd :: Vector3 -> Vector3 -> Vector3
vectorAdd (Vector3 x1 y1 z1) (Vector3 x2 y2 z2) =
    Vector3 (x1 + x2) (y1 + y2) (z1 + z2)

-- | Subtract two vectors
vectorSub :: Vector3 -> Vector3 -> Vector3
vectorSub (Vector3 x1 y1 z1) (Vector3 x2 y2 z2) =
    Vector3 (x1 - x2) (y1 - y2) (z1 - z2)

-- | Multiply vector by scalar
vectorScale :: Float -> Vector3 -> Vector3
vectorScale s (Vector3 x y z) =
    Vector3 (s * x) (s * y) (s * z)

-- | Dot product
dot :: Vector3 -> Vector3 -> Float
dot (Vector3 x1 y1 z1) (Vector3 x2 y2 z2) =
    x1 * x2 + y1 * y2 + z1 * z2

-- | Cross product
cross :: Vector3 -> Vector3 -> Vector3
cross (Vector3 x1 y1 z1) (Vector3 x2 y2 z2) =
    Vector3
        (y1 * z2 - z1 * y2)
        (z1 * x2 - x1 * z2)
        (x1 * y2 - y1 * x2)

-- | Vector length
vectorLength :: Vector3 -> Float
vectorLength (Vector3 x y z) =
    sqrt (x * x + y * y + z * z)

-- | Normalize vector
normalize :: Vector3 -> Vector3
normalize v@(Vector3 x y z) =
    let len = vectorLength v
     in if len == 0 then v else vectorScale (1 / len) v
