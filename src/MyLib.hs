{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}

module MyLib (mainGame) where

import Camera (CameraState (..), updateCameraManual)
import Control.Monad (unless, when)
import Data.Word (Word16, Word8)
import Debug.Trace (trace)
import Foreign
import Foreign.C.Types
import Linear (V2 (..), V3 (..), V4 (..))
import Mesh
import Noise
import Raylib.Core
import Raylib.Core.Camera
import Raylib.Core.Models
import Raylib.Core.Text (drawText)
import Raylib.Types
import Raylib.Util
import Raylib.Util.Colors as Colors

windowWidth, windowHeight :: Int
windowWidth = 1300
windowHeight = 800

assetsPath :: String
assetsPath = "assets/"

data GameState = GameState
    { debugMode :: Bool
    , camera :: CameraState
    , uiCamera :: Camera2D
    , shader :: Shader
    , pointLightPos :: V3 Float
    , cubeModel :: Model
    , voxels :: [(V3 Int, Voxel)]
    , chunkModel :: Model
    }

data VoxelType = Air | Stone | Grass | Dirt
    deriving (Enum, Bounded, Eq, Show)

type Voxel = Word8

toVoxelType :: Voxel -> VoxelType
toVoxelType v
    | fromIntegral v <= fromEnum (maxBound :: VoxelType) = toEnum (fromIntegral v)
    | otherwise = error $ "Invalid voxel type: " ++ show v

fromVoxelType :: VoxelType -> Voxel
fromVoxelType = fromIntegral . fromEnum

voxelColor :: VoxelType -> Color
voxelColor voxel = case voxel of
    Air -> Color 0 0 0 0
    Stone -> Color 100 100 100 255 -- gray
    Grass -> Color 34 255 34 255 -- green
    Dirt -> Color 139 69 19 255 -- brown

voxelSize :: Float
voxelSize = 0.1

allVoxelPositions :: [V3 Int]
allVoxelPositions = [V3 x y z | x <- [0 .. 8], y <- [0 .. 10], z <- [0 .. 8]]

voxel_at :: V3 Int -> VoxelType
voxel_at (V3 x y z)
    | y > topY = Air
    | y == topY = Grass
    | y >= topY - 3 = Dirt
    | otherwise = Stone
  where
    n = noise3D (fromIntegral x) (fromIntegral z) 0
    topY = floor (abs n * 8) :: Int

mainGame :: IO ()
mainGame = do
    window <- initWindow windowWidth windowHeight "PureBlocks - Cube Shader Demo"
    setTargetFPS 60
    disableCursor

    let camera3D =
            Camera3D
                (V3 1 3 3)
                (V3 0.63 2.72 2.11)
                (V3 0 1 0)
                45
                CameraPerspective
        cameraState = CameraState camera3D 90 0 0.005

    let pointLightPos = V3 0 3 2
    shader <- makeShader window pointLightPos
    cubeMesh <- managed window $ genMeshCube voxelSize voxelSize voxelSize
    cubeModel <- managed window $ loadModelFromMesh cubeMesh
    let cubeModel' = setMaterialShader cubeModel 0 shader

    let voxels = map (\pos -> (pos, fromVoxelType (voxel_at pos))) allVoxelPositions

    chunkMesh <- managed window $ pure (meshChunkCulled voxels)
    chunkModel <- managed window $ loadModelFromMesh chunkMesh
    let chunkModel' = setMaterialShader chunkModel 0 shader

    let uiCamera = Camera2D (V2 0 0) (V2 0 0) 1 1
    let gameState =
            GameState
                { debugMode = False
                , camera = cameraState
                , uiCamera = uiCamera
                , shader
                , pointLightPos
                , cubeModel = cubeModel'
                , voxels
                , chunkModel = chunkModel'
                }

    gameLoop window gameState
    closeWindow (Just window)

gameLoop :: WindowResources -> GameState -> IO ()
gameLoop window gs = do
    shouldClose <- windowShouldClose
    unless shouldClose $ do
        frameTime <- getFrameTime
        newCamState <- updateCameraManual gs.camera frameTime

        setShaderValue
            gs.shader
            "viewPos"
            (ShaderUniformVec3 $ camera3D'position (cam3D newCamState))
            window

        ugs <- update gs
        let gs' = ugs{camera = newCamState}

        drawGame window gs'
        gameLoop window gs'

update :: GameState -> IO GameState
update gs = do
    r <- isKeyPressed KeyR
    pure gs{debugMode = if r then not gs.debugMode else gs.debugMode}

drawGame :: WindowResources -> GameState -> IO ()
drawGame window gs = drawing $ do
    clearBackground Colors.black
    mode3D (cam3D gs.camera) (draw3D gs)
    mode2D (gs.uiCamera) (draw2D gs)

draw3D :: GameState -> IO ()
draw3D gs = do
    drawModelWires gs.chunkModel (V3 0 0 0) 1 Colors.white

    drawModel gs.chunkModel (V3 0 0 0) 1 Colors.red

    drawModel gs.cubeModel (V3 0 0 0) 1 Colors.red

    let lightPos = gs.pointLightPos
    drawSphere lightPos 0.2 Colors.yellow
    when gs.debugMode $
        drawSphereWires lightPos 0.2 12 12 Colors.black

draw2D :: GameState -> IO ()
draw2D gs = drawDebug gs

drawDebug :: GameState -> IO ()
drawDebug gs = do
    fps <- getFPS
    when gs.debugMode $ do
        drawText (show fps) 20 20 20 Colors.white
        drawText (show (camera3D'position (cam3D gs.camera))) 20 50 20 Colors.white

drawVoxel :: Model -> Bool -> (V3 Int, Voxel) -> IO ()
drawVoxel _ _ (V3 _ _ _, 0) = pure ()
drawVoxel model wires (V3 x y z, voxel) = do
    let pos =
            V3
                (fromIntegral x * voxelSize)
                (fromIntegral y * voxelSize)
                (fromIntegral z * voxelSize)

    when wires $
        drawModelWires model pos 1.01 Colors.black

    drawModel model pos 1 (voxelColor (toVoxelType voxel))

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
        ambientStrength = 0.1

    setShaderValue shader "pointLightPosition" (ShaderUniformVec3 pointLightPos) window
    setShaderValue shader "pointLightColor" (ShaderUniformVec4 pointLightColor) window
    setShaderValue shader "pointLightStrength" (ShaderUniformFloat lightStrength) window
    setShaderValue shader "specularStrength" (ShaderUniformFloat specular) window
    setShaderValue shader "ambientLightColor" (ShaderUniformVec4 ambientColor) window
    setShaderValue shader "ambientStrength" (ShaderUniformFloat ambientStrength) window

    pure shader
