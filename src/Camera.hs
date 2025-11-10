module Camera (CameraState (..), updateCameraManual) where

import Linear (V2 (..), V3 (..), cross, normalize)
import Raylib.Core
import Raylib.Core.Camera
import Raylib.Types

clamp :: Float -> Float -> Float -> Float
clamp x l h = min h (max x l)

data CameraState = CameraState
    { cam3D :: Camera3D
    , camYaw :: Float
    , camPitch :: Float
    }

updateCameraManual :: CameraState -> Float -> IO CameraState
updateCameraManual state frameTime = do
    let camera = cam3D state
        yaw = camYaw state
        pitch = camPitch state

    w <- isKeyDown KeyW
    s <- isKeyDown KeyS
    a <- isKeyDown KeyA
    d <- isKeyDown KeyD
    shiftDown <- isKeyDown KeyLeftShift
    spaceDown <- isKeyDown KeySpace

    delta <- getMouseDelta
    let V2 dx dy = delta
        sensitivity = 0.15
        newYaw = yaw - dx * sensitivity
        newPitch = clamp (-89) 89 (pitch - dy * sensitivity)

    let yawRad = newYaw * pi / 180
        pitchRad = newPitch * pi / 180

        forwardFull =
            normalize $
                V3
                    (cos pitchRad * sin yawRad)
                    (sin pitchRad)
                    (cos pitchRad * cos yawRad)

        forwardH = normalize $ V3 (vector3'x forwardFull) 0 (vector3'z forwardFull)
        rightH = normalize $ cross forwardH (V3 0 1 0)
        up = V3 0 1 0

    let speed = 5 * frameTime
        moveVec =
            (if w then forwardH else V3 0 0 0)
                + (if s then negate forwardH else V3 0 0 0)
                + (if a then negate rightH else V3 0 0 0)
                + (if d then rightH else V3 0 0 0)
                + (if shiftDown then negate up else V3 0 0 0)
                + (if spaceDown then up else V3 0 0 0)

        newPos = camera3D'position camera + moveVec * pure speed
        newTarget = newPos + forwardFull

    let newCamera =
            camera
                { camera3D'position = newPos
                , camera3D'target = newTarget
                , camera3D'up = up
                }

    return CameraState{cam3D = newCamera, camYaw = newYaw, camPitch = newPitch}
