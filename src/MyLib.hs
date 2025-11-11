{-# LANGUAGE PatternSynonyms #-}

module MyLib (mainGame) where

import Control.Monad (unless, when)
import Numeric (showFFloat)

import Raylib.Core
import Raylib.Core.Camera
import Raylib.Core.Models
import Raylib.Core.Text (drawText)
import Raylib.Types
import Raylib.Util
import Raylib.Util.Colors as Colors

import Camera (CameraState (..), updateCameraManual)
import Linear (V3 (..), V4 (..))

windowWidth, windowHeight :: Int
windowWidth = 1300
windowHeight = 800

assetsPath :: String
assetsPath = "assets/"

data GameState = GameState
    { gsDebugMode :: Bool
    , gsCamera :: CameraState
    , gsShader :: Shader
    , gsPointLightPos :: V3 Float
    , gsCubeModel :: Model
    }

mainGame :: IO ()
mainGame = do
    window <- initWindow windowWidth windowHeight "Cube Shader Demo"
    setTargetFPS 60
    disableCursor

    let camera3D =
            Camera3D
                (V3 1 3 3)
                (V3 0.63 2.72 2.11)
                (V3 0 1 0)
                45
                CameraPerspective
        camState = CameraState camera3D 90 0 0.005

    let pointLightPos = V3 0 3 2
    shader <- makeShader window pointLightPos
    cubeMesh <- managed window $ genMeshCube 2 2 2
    cubeModel <- managed window $ loadModelFromMesh cubeMesh
    let cubeModel' = setMaterialShader cubeModel 0 shader

    let gameState =
            GameState
                { gsDebugMode = False
                , gsCamera = camState
                , gsShader = shader
                , gsPointLightPos = pointLightPos
                , gsCubeModel = cubeModel'
                }

    gameLoop window gameState

    closeWindow (Just window)

gameLoop :: WindowResources -> GameState -> IO ()
gameLoop window gs = do
    shouldClose <- windowShouldClose
    unless shouldClose $ do
        frameTime <- getFrameTime

        newCamState <- updateCameraManual (gsCamera gs) frameTime
        setShaderValue (gsShader gs) "viewPos" (ShaderUniformVec3 $ camera3D'position (cam3D newCamState)) window

        ugs <- update gs
        let gs' = ugs{gsCamera = newCamState}

        drawGame window gs'

        gameLoop window gs'

update :: GameState -> IO GameState
update gs = do
    r <- isKeyPressed KeyR
    let newDebug = if r then not (gsDebugMode gs) else gsDebugMode gs
    return gs{gsDebugMode = newDebug}

drawGame :: WindowResources -> GameState -> IO ()
drawGame window gs = drawing $ do
    clearBackground Colors.black

    mode3D (cam3D $ gsCamera gs) (draw3D gs)

    drawText (show (cam3D (gsCamera gs))) 20 20 5 Colors.white
    putStrLn $ show (cam3D (gsCamera gs))

draw3D :: GameState -> IO ()
draw3D gs = do
    drawModel (gsCubeModel gs) (V3 0 1 0) 1 Colors.orange
    when (gsDebugMode gs) $
        drawModelWires (gsCubeModel gs) (V3 0 1 0) 1 Colors.black

    let lightPos = gsPointLightPos gs
        lightColor = Colors.yellow

    drawSphere lightPos 0.2 lightColor
    when (gsDebugMode gs) $
        drawSphereWires lightPos 0.2 12 12 Colors.black

clamp :: Float -> Float -> Float -> Float
clamp x l h = min h (max x l)

makeShader :: WindowResources -> Vector3 -> IO Shader
makeShader window pos = do
    let vert = assetsPath ++ "lighting.vert"
        frag = assetsPath ++ "lighting.frag"
    shader <- managed window $ loadShader (Just vert) (Just frag)

    let pointLightPos = pos
        pointLightColor = V4 1 1 1 1
        lightStrength = 1.0
        specular = 0.5
        ambientColor = V4 1 1 0 1
        ambientStrength = 0.8

    setShaderValue shader "pointLightPosition" (ShaderUniformVec3 pointLightPos) window
    setShaderValue shader "pointLightColor" (ShaderUniformVec4 pointLightColor) window
    setShaderValue shader "pointLightStrength" (ShaderUniformFloat lightStrength) window
    setShaderValue shader "specularStrength" (ShaderUniformFloat specular) window
    setShaderValue shader "ambientLightColor" (ShaderUniformVec4 ambientColor) window
    setShaderValue shader "ambientStrength" (ShaderUniformFloat ambientStrength) window

    return shader
