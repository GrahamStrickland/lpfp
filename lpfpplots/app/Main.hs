{-# OPTIONS -Wall #-}

import Ch07.PlotYRock20 (yRock20Plot)
import Ch07.PlotYRock30 (yRock30Plot)
import Ch07.SinPlot (sinPlot)
import Ch09.RockTrajectory (plot1)
import Ch10.BallSpeed (posBallPlot, speedRateChangeBallPlot)
import Ch11.CosSinPlot (plotCosSin)
import Ch11.PlotPath (plotTXPairs)
import Ch11.QuadraticPlot (plotQuadratic)
import Ch11.SinApprox (plotApproxSin)
import Ch14.Newton2 (bikeGraph, bikeGraphSmooth, carGraph, carPosGraph, childGraph, eulerDEPlot, eulerPlot, pedalCoastAirGraph, pedalCoastAirPosGraph)
import Ch15.Mechanics1D (ballGraph, dampedHOGraph, dampedHOGraph3, dropVelocityPositionGraph, dropVelocityPositionGraph2, dropVelocityTimeGraph, dropVelocityTimeGraph2, linearSpringComparisonGraph, linearSpringGraph, ljGraph, ljGraph2, springFrictionPositionGraph, vdpPhasePlanePlot)
import System.Command
import System.Directory
import System.FilePath.Posix (dropExtension, takeExtension, (</>))

rockTrajectoryPlot1 :: IO ()
rockTrajectoryPlot1 = Ch09.RockTrajectory.plot1

carGraphAction :: IO ()
carGraphAction = Ch14.Newton2.carGraph

carPosGraphAction :: IO ()
carPosGraphAction = Ch14.Newton2.carPosGraph

childGraphAction :: IO ()
childGraphAction = Ch14.Newton2.childGraph

bikeGraphAction :: IO ()
bikeGraphAction = Ch14.Newton2.bikeGraph

pedalCoastAirGraphAction :: IO ()
pedalCoastAirGraphAction = Ch14.Newton2.pedalCoastAirGraph

pedalCoastAirPosGraphAction :: IO ()
pedalCoastAirPosGraphAction = Ch14.Newton2.pedalCoastAirPosGraph

bikeGraphSmoothAction :: IO ()
bikeGraphSmoothAction = Ch14.Newton2.bikeGraphSmooth

eulerGraphAction :: IO ()
eulerGraphAction = Ch14.Newton2.eulerPlot

eulerDEGraphAction :: IO ()
eulerDEGraphAction = Ch14.Newton2.eulerDEPlot

dampedHOGraphAction :: IO ()
dampedHOGraphAction = Ch15.Mechanics1D.dampedHOGraph

dampedHOGraphAction3 :: IO ()
dampedHOGraphAction3 = Ch15.Mechanics1D.dampedHOGraph3

ballGraphAction :: IO ()
ballGraphAction = Ch15.Mechanics1D.ballGraph

linearSpringGraphAction :: IO ()
linearSpringGraphAction = Ch15.Mechanics1D.linearSpringGraph

dropVelocityTimeGraphAction :: IO ()
dropVelocityTimeGraphAction = Ch15.Mechanics1D.dropVelocityTimeGraph

dropVelocityTimeGraphAction2 :: IO ()
dropVelocityTimeGraphAction2 = Ch15.Mechanics1D.dropVelocityTimeGraph2

dropVelocityPositionGraphAction :: IO ()
dropVelocityPositionGraphAction = Ch15.Mechanics1D.dropVelocityPositionGraph

dropVelocityPositionGraphAction2 :: IO ()
dropVelocityPositionGraphAction2 = Ch15.Mechanics1D.dropVelocityPositionGraph2

linearSpringComparisonGraphAction :: IO ()
linearSpringComparisonGraphAction = Ch15.Mechanics1D.linearSpringComparisonGraph

springFrictionPositionGraphAction :: IO ()
springFrictionPositionGraphAction = Ch15.Mechanics1D.springFrictionPositionGraph

ljGraphAction :: IO ()
ljGraphAction = Ch15.Mechanics1D.ljGraph

ljGraphAction2 :: IO ()
ljGraphAction2 = Ch15.Mechanics1D.ljGraph2

vdpPhasePlanePlotAction :: IO ()
vdpPhasePlanePlotAction = Ch15.Mechanics1D.vdpPhasePlanePlot

filePathHasExtension :: String -> FilePath -> Bool
filePathHasExtension ext f = takeExtension f == ext

getFilePathsWithExtension :: [FilePath] -> String -> [FilePath]
getFilePathsWithExtension files ext = filter (filePathHasExtension ext) files

convertEPSToPDF :: FilePath -> IO ()
convertEPSToPDF f = command [] "ps2pdf" ["-dEPSCrop", f, dropExtension f ++ ".pdf"]

main :: IO ()
main = do
    createDirectoryIfMissing False "plots"

    -- Chapter 7
    sinPlot
    yRock20Plot
    yRock30Plot

    -- Chapter 9
    rockTrajectoryPlot1

    -- Chapter 10
    posBallPlot
    speedRateChangeBallPlot

    -- Chapter 11
    plotQuadratic
    plotCosSin
    plotApproxSin
    plotTXPairs

    -- Chapter 14
    carGraphAction
    carPosGraphAction
    childGraphAction
    bikeGraphAction
    pedalCoastAirGraphAction
    bikeGraphSmoothAction
    pedalCoastAirPosGraphAction
    eulerGraphAction
    eulerDEGraphAction

    -- Chapter 15
    dampedHOGraphAction
    dampedHOGraphAction3
    ballGraphAction
    linearSpringGraphAction
    dropVelocityTimeGraphAction
    dropVelocityTimeGraphAction2
    dropVelocityPositionGraphAction
    dropVelocityPositionGraphAction2
    linearSpringComparisonGraphAction
    springFrictionPositionGraphAction
    ljGraphAction
    ljGraphAction2
    vdpPhasePlanePlotAction

    files <- getDirectoryContents "plots"
    let epsFilePaths = map ("plots/" </>) (getFilePathsWithExtension files ".eps")
    mapM_ convertEPSToPDF epsFilePaths

    print "Plots finished"
