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

import Camera (CameraState (..), updateCameraManual) -- import your camera module
import Linear (V3 (..), V4 (..))

-- | Window dimensions
windowWidth, windowHeight :: Int
windowWidth = 1300
windowHeight = 800

assetsPath :: String
assetsPath = "assets/"

-- | Data class holding all mutable game state
data GameState = GameState
    { gsCamera :: CameraState
    , gsShader :: Shader
    , gsPointLightPos :: V3 Float
    , gsCubeModel :: Model
    }

-- | Entry point
mainGame :: IO ()
mainGame = do
    window <- initWindow windowWidth windowHeight "Cube Shader Demo"
    setTargetFPS 60
    disableCursor

    let camera3D =
            Camera3D
                (V3 1 3 3)
                (V3 0 0 0)
                (V3 0 1 0)
                45
                CameraPerspective
        camState = CameraState camera3D 90 0

    let vert = assetsPath ++ "lighting.vert"
        frag = assetsPath ++ "lighting.frag"
    shader <- managed window $ loadShader (Just vert) (Just frag)

    let pointLightPos = V3 0 3 2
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

    cubeMesh <- managed window $ genMeshCube 2 2 2
    cubeModel <- managed window $ loadModelFromMesh cubeMesh
    let cubeModel' = setMaterialShader cubeModel 0 shader

    let gameState =
            GameState
                { gsCamera = camState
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

        let gs' = gs{gsCamera = newCamState}

        drawGame window gs'

        gameLoop window gs'

drawGame :: WindowResources -> GameState -> IO ()
drawGame window gs = drawing $ do
    clearBackground Colors.black

    mode3D (cam3D $ gsCamera gs) (draw3D gs)

draw3D :: GameState -> IO ()
draw3D gs = do
    drawModel (gsCubeModel gs) (V3 0 1 0) 1 Colors.orange
    drawModelWires (gsCubeModel gs) (V3 0 1 0) 1 Colors.black

clamp :: Float -> Float -> Float -> Float
clamp x l h = min h (max x l)
