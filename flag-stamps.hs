#!/usr/bin/env stack
{- stack script --resolver lts-24.65 
    --package linear
    --package lens
    --package svg-tree
    --package waterfall-cad
    --package waterfall-cad-svg
    --extra-dep waterfall-cad-0.9.0.0
    --extra-dep waterfall-cad-svg-0.9.0.0
    --extra-dep opencascade-hs-0.9.0.0
-}
module Main where

import qualified Waterfall as W
import Waterfall.SVG.FromSVG (parsePath, convertPathCommands)
import Data.Foldable (fold, foldl', find)
import Control.Monad (forM_)
import Control.Lens ((^.), (.~), (%~), (&)) 
import Linear hiding (outer)
import qualified Graphics.Svg as Svg

writeOutput :: FilePath -> W.Solid -> IO ()
writeOutput path solid = W.writeSTL 0.05 ("output/" <> path) $ solid

getPaths :: Svg.Document -> String -> [W.Path2D]
getPaths doc shapeId = 
    let elements = doc ^. Svg.elements
        hasId elem = (elem ^. Svg.drawAttr . Svg.attrId) == Just shapeId
        Just (Svg.PathTree path) = find hasId elements
        pathCommands = path ^. Svg.pathDefinition
        Right paths = convertPathCommands pathCommands
    in W.uScale2D 0.1 <$> paths

flagDims :: V3 Double
flagDims = V3 80 48 7 -- * (V3 1.5 1.5 1) 

parseAndCombine = fmap (W.uScale2D 0.1) . fold . parsePath

xor a b = (a `W.difference` b) <> (b `W.difference` a)

combinePaths' :: [W.Path2D]  -> W.Solid
combinePaths' = 
    foldl1 xor . fmap (W.prism (flagDims ^. _z) . W.makeShape)

combinePaths :: [W.Path2D] -> [W.Path2D] -> W.Solid
combinePaths outerPaths holePaths = 
    let extrudePath = mconcat . fmap (W.prism (flagDims ^. _z) . W.makeShape)
    in (`W.difference` extrudePath holePaths) . extrudePath $ outerPaths


handle = W.unitCylinder 
            & W.scale (V3 10 10 2)
            & W.translate (unit _y ^* (flagDims ^. _y ) * 0.5)
handles = (id <> (W.translate (unit _x ^* (flagDims ^. _x)))) handle

makeStamp :: W.Solid -> W.Solid
makeStamp stampShape = 
    let base = W.box (flagDims & _z .~ 5)
            & W.roundConditionalFillet (W.whenEndpointsNearlyEqual _xy 2)
    in base <> stampShape <> handles

flagStampGuide = 
    let hole = W.box (flagDims + (V3 0.5 0.5 0))
            & W.translate (V3 (-0.25) (-0.25) 0)
        wallT = 5
        outer = W.box (flagDims + (V3 1 1 0 ^* wallT * 2) - (unit _z))
            & W.translate (V3 (-1) (-1) 0 ^* wallT)
            & W.roundConditionalFillet (W.whenEndpointsNearlyEqual _xy 2)
        in outer `W.difference` (hole <> W.offset 0.25 handles)

writeWelshFlag = do
    Just flagDoc <- Svg.loadSvgFile "svgs/wales-thick.svg"
    let dragonInner = getPaths flagDoc "inner"
        dragonOuter = getPaths flagDoc "outer"
        dragonOuterHoles = getPaths flagDoc "outerHoles"
        outer = combinePaths dragonOuter (dragonOuterHoles <> dragonInner)
        outer' = combinePaths dragonOuter dragonOuterHoles
        field = W.unitCube 
            & W.scale (flagDims & _y %~ (/2))
            & W.translate (flagDims ^* 0.5 & _xz .~ zero)
            & (`W.difference` outer')

    writeOutput "flag-stamp-outline.stl" (makeStamp outer)
    writeOutput "flag-stamp-outer.stl" (makeStamp outer')
    writeOutput "flag-stamp-background.stl" (makeStamp field)
    writeOutput "flag-stamp-guide.stl" flagStampGuide

writeTree = do 
    Just treeDoc <- Svg.loadSvgFile "svgs/christmas-tree.svg"
    let rotate = fmap (W.mirror2D (unit _y) . W.rotate2D (-pi/2))
        treeOuter = rotate $ getPaths treeDoc "outer"
        treeOuterHoles = rotate $ getPaths treeDoc "outerHoles"
        treeGreen = rotate $ getPaths treeDoc "tree"
        treeRed = rotate $ getPaths treeDoc "decorations"
        treeOutline = combinePaths treeOuter (treeGreen <> treeRed <> treeOuterHoles)
       
    writeOutput "tree-stamp-outline.stl" (makeStamp treeOutline)
    writeOutput "tree-stamp-green.stl" (makeStamp (combinePaths treeGreen []))
    writeOutput "tree-stamp-red.stl" (makeStamp (combinePaths treeRed []))


writeGift = do 
    Just treeDoc <- Svg.loadSvgFile "svgs/gift.svg"
    let rotate = fmap (W.mirror2D (unit _y) . W.rotate2D (-pi/2))
        outline = rotate $ getPaths treeDoc "outline"
        box = rotate $ getPaths treeDoc "box"
        ribbon = rotate $ getPaths treeDoc "ribbon"
        shapeOutline = combinePaths outline (box <> ribbon)
       
    writeOutput "gift-stamp-outline.stl" (makeStamp shapeOutline)
    writeOutput "gift-stamp-green.stl" (makeStamp (combinePaths box []))
    writeOutput "gift-stamp-red.stl" (makeStamp (combinePaths ribbon []))


writeRobin = do 
    Just doc <- Svg.loadSvgFile "robin.svg"
    let cols = ["black", "green", "red", "brown"]
    forM_ cols $ \col ->
        writeOutput ("robin-stamp-" <> col <> ".stl") (makeStamp $ combinePaths' (getPaths doc col))   
        
writeMerryChristmas = do 
    Just doc <- Svg.loadSvgFile "svgs/merry-christmas.svg"
    writeOutput ("merry-christmas.stl") (makeStamp $ combinePaths' (getPaths doc "text"))   

main = do
    writeWelshFlag
    writeTree
    writeGift
    writeRobin
    writeMerryChristmas
