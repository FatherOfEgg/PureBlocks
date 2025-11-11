module Camera where

import Linear (V2 (..), V3 (..), cross, normalize)
import Raylib.Core
import Raylib.Core.Camera
import Raylib.Types

clamp :: Float -> Float -> Float -> Float
clamp x l h = min h (max l x)

data CameraState = CameraState
    { cam3D :: Camera3D
    , camYaw :: Float
    , camPitch :: Float
    , sensitivity :: Float
    }

deg2rad :: Float -> Float
deg2rad deg = deg * pi / 180

rad2deg :: Float -> Float
rad2deg rad = rad * 180 / pi

updateCameraManual :: CameraState -> Float -> IO CameraState
updateCameraManual state frameTime = do
    let camera = cam3D state
        yaw = camYaw state
        pitch = camPitch state
        sens = sensitivity state

    -- Tastatur abfragen
    w <- isKeyDown KeyW
    s <- isKeyDown KeyS
    a <- isKeyDown KeyA
    d <- isKeyDown KeyD
    shiftDown <- isKeyDown KeyLeftShift
    spaceDown <- isKeyDown KeySpace

    -- Mausbewegung
    V2 dx dy <- getMouseDelta
    let newYaw = yaw + dx * sens -- nur Yaw horizontal ändern
        newPitch = clamp (pitch - dy * sens) (-deg2rad 80) (deg2rad 80) -- Blickhöhe nur für Target

    -- Blickrichtung
    let forwardDir =
            normalize $ V3 (cos newYaw * cos newPitch) (sin newPitch) (sin newYaw * cos newPitch)

    -- horizontale Richtung für Bewegung
    let forwardH = normalize $ V3 (vector3'x forwardDir) 0 (vector3'z forwardDir)
        rightH = normalize $ cross forwardH (V3 0 1 0)
        up = V3 0 1 0

    -- Geschwindigkeit und Bewegung
    let speed = 5 * frameTime
        moveVec =
            (if w then forwardH else V3 0 0 0)
                + (if s then negate forwardH else V3 0 0 0)
                + (if a then negate rightH else V3 0 0 0)
                + (if d then rightH else V3 0 0 0)
                + (if spaceDown then up else V3 0 0 0)
                + (if shiftDown then negate up else V3 0 0 0)

        newPos = camera3D'position camera + moveVec * pure speed
        newTarget = newPos + forwardDir

        newCamera =
            camera
                { camera3D'position = newPos
                , camera3D'target = newTarget
                , camera3D'up = up
                }

    return
        CameraState
            { cam3D = newCamera
            , camYaw = newYaw
            , camPitch = newPitch
            , sensitivity = sens
            }
