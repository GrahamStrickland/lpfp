{-# OPTIONS_GHC -Wall #-}
{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}

module Ch15.Mechanics1D where 

import Graphics.Gnuplot.Simple

import Ch10.SimpleVec (R)
import Ch11.SinApprox (customLabel)
import Ch14.Newton2 (fAir)

type Time     = R
type TimeStep = R
type Mass     = R
type Position = R
type Velocity = R
type Force    = R

type State1D = (Time,Position,Velocity)

newtonSecond1D :: Mass
               -> [State1D -> Force]    -- force funcs
               -> State1D               -- current state
               -> (R,R,R)               -- deriv of state
newtonSecond1D m fs (t,x0,v0)
    = let fNet = sum [f (t,x0,v0) | f <- fs]
          acc = fNet / m
      in (1,v0,acc)

euler1D :: R                    -- time step dt
        -> (State1D -> (R,R,R)) -- differential equation
        -> State1D -> State1D   -- state-update function
euler1D dt deriv (t0,x0,v0)
    = let (_, _, dvdt) = deriv (t0,x0,v0)
          t1 = t0 + dt
          x1 = x0 + v0 * dt
          v1 = v0 + dvdt * dt
      in (t1,x1,v1)

updateTXV :: R                  -- time interval dt
          -> Mass
          -> [State1D -> Force] -- list of force funcs
          -> State1D -> State1D -- state-update function
updateTXV dt m fs = euler1D dt (newtonSecond1D m fs)

statesTXV :: R                  -- time step
          -> Mass
          -> State1D            -- initial state
          -> [State1D -> Force] -- list of force funcs
          -> [State1D]          -- infinite list of states
statesTXV dt m txv0 fs = iterate (updateTXV dt m fs) txv0

-- assume that dt is the same between adjacent pairs
velocity1D :: [State1D]         -- infinite list
           -> Time -> Velocity  -- velocity function
velocity1D sts t
    = let (t0,_,_) = sts !! 0
          (t1,_,_) = sts !! 1
          dt = t1 - t0
          numSteps = abs $ round (t / dt)
          (_,_,v0) = sts !! numSteps
      in v0

velocityFtxv :: R                   -- time step
             -> Mass
             -> State1D             -- initial state
             -> [State1D -> Force]  -- list of force funcs
             -> Time -> Velocity    -- velocity function
velocityFtxv dt m txv0 fs = velocity1D (statesTXV dt m txv0 fs)

-- assume that dt is the same between adjacent pairs
position1D :: [State1D]         -- infinite list
           -> Time -> Position  -- position function
position1D sts t
    = let (t0,_,_) = sts !! 0
          (t1,_,_) = sts !! 1
          dt = t1 - t0
          numSteps = abs $ round (t / dt)
          (_,x0,_) = sts !! numSteps
      in x0

positionFtxv :: R                   -- time step
             -> Mass
             -> State1D             -- initial state
             -> [State1D -> Force]  -- list of force funcs
             -> Time -> Position    -- position function
positionFtxv dt m txv0 fs = position1D (statesTXV dt m txv0 fs)

springForce :: R -> State1D -> Force
springForce k (_,x0,_) = -k * x0

dampedHOForces :: [State1D -> Force]
dampedHOForces = [springForce 0.8
                 ,\(_,_,v0) -> fAir 2 1.225 (pi * 0.02**2) v0
                 ,\_ -> -0.0027 * 9.80665
                 ]

dampedHOStates :: [State1D]
dampedHOStates = statesTXV 0.001 0.0027 (0.0,0.1,0.0) dampedHOForces

dampedHOGraph :: IO ()
dampedHOGraph
    = plotPath [Title "Ping Pong Ball on a Slinky"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,EPS "plots/dho.eps"
               ,Key Nothing
               ] [(t,x) | (t,x,_) <- take 3000 dampedHOStates]

pingpongPosition :: Time -> Velocity
pingpongPosition = positionFtxv 0.001 0.0027 (0,0.1,0) dampedHOForces

dampedHOGraph2 :: IO ()
dampedHOGraph2
    = plotFunc [Title "Ping Pong Ball on a Slinky"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,Key Nothing
               ] [0,0.01..3] pingpongPosition

pingpongVelocity :: Time -> Velocity
pingpongVelocity = velocityFtxv 0.001 0.0027 (0,0.1,0) dampedHOForces

dampedHOGraph3 :: IO ()
dampedHOGraph3
    = plotFunc [Title "Ping Pong Ball on a Slinky"
               ,XLabel "Time (s)"
               ,YLabel "Velocity (m/s)"
               ,EPS "plots/dho2.eps"
               ,Key Nothing
               ] [0,0.01..3] pingpongVelocity

eulerCromer1D :: R                      -- time step dt
              -> (State1D -> (R,R,R))   -- differential equation
              -> State1D -> State1D     -- state-update function
eulerCromer1D dt deriv (t0,x0,v0)
    = let (_, _, dvdt) = deriv (t0,x0,v0)
          t1 = t0 + dt
          x1 = x0 + v1 * dt
          v1 = v0 + dvdt * dt
      in (t1,x1,v1)

updateTXVEC :: R                    -- time interval dt
            -> Mass
            -> [State1D -> Force]   -- list of force funcs
            -> State1D -> State1D   -- state-update function
updateTXVEC dt m fs = eulerCromer1D dt (newtonSecond1D m fs)

type UpdateFunction s = s -> s

type DifferentialEquation s ds = s -> ds

type NumericalMethod s ds = DifferentialEquation s ds -> UpdateFunction s

solver :: NumericalMethod s ds -> DifferentialEquation s ds -> s -> [s]
solver method = iterate . method

class RealVectorSpace ds where
    (+++) :: ds -> ds -> ds
    scale :: R -> ds -> ds

instance RealVectorSpace (R,R,R) where
    (dtdt0, dxdt0, dvdt0) +++ (dtdt1, dxdt1, dvdt1)
        = (dtdt0 + dtdt1, dxdt0 + dxdt1, dvdt0 + dvdt1)
    scale w (dtdt0, dxdt0, dvdt0) = (w * dtdt0, w * dxdt0, w * dvdt0)

class RealVectorSpace ds => Diff s ds where
    shift :: R -> ds -> s -> s

instance Diff State1D (R,R,R) where
    shift dt (dtdt,dxdt,dvdt) (t,x,v)
        = (t + dtdt * dt, x + dxdt * dt, v + dvdt * dt)

euler :: Diff s ds => R -> (s -> ds) -> s -> s
euler dt deriv st0 = shift dt (deriv st0) st0

rungeKutta4 :: Diff s ds => R -> (s -> ds) -> s -> s
rungeKutta4 dt deriv st0
    = let m0 = deriv                  st0
          m1 = deriv (shift (dt/2) m0 st0)
          m2 = deriv (shift (dt/2) m1 st0)
          m3 = deriv (shift  dt    m2 st0)
      in shift (dt/6) (m0 +++ m1 +++ m1 +++ m2 +++ m2 +++ m3) st0

exponential :: DifferentialEquation (R,R,R) (R,R,R)
exponential (_,x0,v0) = (1,v0,x0)

ballPosition :: Time -> Position
ballPosition = positionFtxv 0.001 1 (0,0,10) [\_ -> -9.80665]

ballGraph :: IO ()
ballGraph
    = plotFunc [Title "Ball Height"
               ,XLabel "Time (s)"
               ,YLabel "Height (m)"
               ,EPS "plots/15_1.eps"
               ,Key Nothing
               ] [0,0.01..2] ballPosition

pingpongStates1D :: [State1D]
pingpongStates1D = statesTXV 0.1 0.0027 (0,0.1,0) dampedHOForces

euler1D2 :: R                    -- time step dt
         -> ((R,R,R) -> (R,R,R)) -- differential equation
         -> (R,R,R) -> (R,R,R)   -- state-update function
euler1D2 dt deriv (t0,x0,v0)
    = let (_, _, dvdt) = deriv (t0,x0,v0)
          t1 = t0 + dt
          x1 = x0 + v0 * dt
          v1 = v0 + dvdt * dt
      in (t1,x1,v1)

update2 :: (R,R,R)  -- starting state
        -> (R,R,R)  -- ending state
update2 = euler1D2 0.1 (\(t0,x0,v0) -> (0, 0, (-3) * x0 + 4 * cos (2 * t0) - 2 * v0))

linearSpringPosition :: R -> (Time -> Position)
linearSpringPosition dt = positionFtxv dt 3 (0,0.01,0) [springForce 100000]

goodApprox :: Time -> Position
goodApprox = linearSpringPosition 0.00001 

badApprox :: Time -> Position
badApprox = linearSpringPosition 0.0005

linearSpringGraph :: IO ()
linearSpringGraph
    = plotFuncs [Title "Spring-Mass Position"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,XRange (0,0.2)
               ,EPS "plots/15_5.eps"
               ,Key Nothing
               ,customLabel (0.065,0) "Exact"
               ,customLabel (0.145,-0.012) "dt = 0.00001"
               ,customLabel (0.13,0.035) "dt = 0.005"
               ] 
               [0,0.001..0.2]
               [\t -> 0.01 * cos (sqrt (100000 / 3) * t), goodApprox, badApprox]

dropHeightForces :: Mass -> R -> [State1D -> Force]
dropHeightForces m r = [\(_,_,v0) -> fAir 2 1.225 (pi * r**2) v0
                 ,\_ -> -m * 9.80665
                 ]

dropStates1D :: Mass -> R -> R -> [State1D]
dropStates1D m r h = statesTXV 0.1 m (0,h,0) (dropHeightForces m r)

pingpongDropStates1D :: R -> [State1D]
pingpongDropStates1D h = dropStates1D 0.0027 0.019 h

bowlingBallDropStates1D :: R -> [State1D]
bowlingBallDropStates1D h = dropStates1D 5.4 0.108 h

dropVelocityTimeGraph :: IO ()
dropVelocityTimeGraph
    = plotFuncs [Title "Velocity as a function of time"
                ,XLabel "Time (s)"
                ,YLabel "Velocity (m/s)"
                ,XRange (0,10)
                ,EPS "plots/15_6_i.eps"
                ,Key Nothing
                ,customLabel (0.5,-3) "Ping-Pong ball"
                ,customLabel (2,  -15) "Bowling ball"
                ] [0,0.1..10] 
                  [velocity1D (pingpongDropStates1D 100)
                  ,velocity1D (bowlingBallDropStates1D 100)
                  ]

dropVelocityTimeGraph2 :: IO ()
dropVelocityTimeGraph2
    = plotFuncs [Title "Velocity as a function of time"
               ,XLabel "Time (s)"
               ,YLabel "Velocity (m/s)"
               ,XRange (0,10)
               ,EPS "plots/15_6_ii.eps"
               ,Key Nothing
               ,customLabel (0.5,-3) "Ping-Pong ball"
               ,customLabel (2,  -15) "Bowling ball"
               ] [0,0.1..10] 
                 [velocity1D (pingpongDropStates1D 500)
                 ,velocity1D (bowlingBallDropStates1D 500)
                 ]

aboveGround :: [State1D] -> [State1D]
aboveGround = takeWhile (\(_,x,_) -> x >= 0)

dropVelocityPositionGraph :: IO ()
dropVelocityPositionGraph
    = plotPaths [Title "Velocity as a function of position"
                ,XLabel "Position (m)"
                ,YLabel "Velocity (m/s)"
                ,XRange (100,0)
                ,EPS "plots/15_6_iii.eps"
                ,Key Nothing
                ,customLabel (80,-6)  "Ping-Pong ball"
                ,customLabel (60,-22) "Bowling ball"
                ]
                [reverse [(x,v) | (_,x,v) <- aboveGround (pingpongDropStates1D 100)]
                ,reverse [(x,v) | (_,x,v) <- aboveGround (bowlingBallDropStates1D 100)]
                ]
                
dropVelocityPositionGraph2 :: IO ()
dropVelocityPositionGraph2
    = plotPaths [Title "Velocity as a function of position"
                ,XLabel "Position (m)"
                ,YLabel "Velocity (m/s)"
                ,XRange (500,0)
                ,EPS "plots/15_6_iv.eps"
                ,Key Nothing
                ,customLabel (400,-6)  "Ping-Pong ball"
                ,customLabel (400,-28) "Bowling ball"
                ]
                [reverse [(x,v) | (_,x,v) <- aboveGround (pingpongDropStates1D 500)]
                ,reverse [(x,v) | (_,x,v) <- aboveGround (bowlingBallDropStates1D 500)]
                ]

eulerApprox :: Time -> Position
eulerApprox = linearSpringPosition 0.0001 

statesTXVEC :: R                  -- time step
            -> Mass
            -> State1D            -- initial state
            -> [State1D -> Force] -- list of force funcs
            -> [State1D]          -- infinite list of states
statesTXVEC dt m txv0 fs = iterate (updateTXVEC dt m fs) txv0

positionFtxvEC :: R                   -- time step
               -> Mass
               -> State1D             -- initial state
               -> [State1D -> Force]  -- list of force funcs
               -> Time -> Position    -- position function
positionFtxvEC dt m txv0 fs = position1D (statesTXVEC dt m txv0 fs)

velocityFtxvEC :: R                   -- time step
               -> Mass
               -> State1D             -- initial state
               -> [State1D -> Force]  -- list of force funcs
               -> Time -> Velocity    -- velocity function
velocityFtxvEC dt m txv0 fs = velocity1D (statesTXVEC dt m txv0 fs)

linearSpringPositionEC :: R -> (Time -> Position)
linearSpringPositionEC dt = positionFtxvEC dt 3 (0,0.01,0) [springForce 100000]

ecApprox :: Time -> Position
ecApprox = linearSpringPosition 0.0001

linearSpringComparisonGraph :: IO ()
linearSpringComparisonGraph
    = plotFuncs [Title "Spring-Mass Displacement"
               ,XLabel "Time (s)"
               ,YLabel "Displacement (m)"
               ,XRange (0,0.1)
               ,EPS "plots/15_7.eps"
               ,Key Nothing
               ,customLabel (0.0475,-0.005) "Exact"
               ,customLabel (0.06,0.012) "Euler"
               ,customLabel (0.07,0.012) "Euler-Cromer"
               ] 
               [0,0.0001..0.1]
               [\t -> 0.01 * cos (sqrt (100000 / 3) * t), eulerApprox, ecApprox]


kineticFrictionHorizontal :: State1D -> Force
kineticFrictionHorizontal (_,_,v) = -0.3 * 3 * 12 * signum v

springFrictionPosition :: R -> (Time -> Position)
springFrictionPosition dt = positionFtxv dt 3 (0,1,0) [springForce 12
                                                        ,kineticFrictionHorizontal
                                                        ]

springFrictionPositionGraph :: IO ()
springFrictionPositionGraph
    = plotFunc [Title "Spring-Mass Position"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,EPS "plots/15_8.eps"
               ,Key Nothing
               ] [0,0.01..2] (springFrictionPosition 0.001)

earthGravity :: Mass -> State1D -> Force
earthGravity m _ = let g = 9.80665
                   in -m * g

type MState = (Time,Mass,Position,Velocity)

earthGravity2 :: MState -> Force
earthGravity2 (_,m,_,_) = let g = 9.80665
                          in -m * g

newtonSecond1D2 :: [MState -> Force]    -- force funcs
                -> MState               -- current state
                -> (R,R,R,R)            -- deriv of state
newtonSecond1D2 fs (t,m,x0,v0)
    = let fNet = sum [f (t,m,x0,v0) | f <- fs]
          acc = fNet / m
      in (1,m,v0,acc)

euler1D3 :: R                       -- time step dt
         -> (MState -> (R,R,R,R))   -- differential equation
         -> MState -> MState        -- state-update function
euler1D3 dt deriv (t0,m,x0,v0)
    = let (_, _, _, dvdt) = deriv (t0,m,x0,v0)
          t1 = t0 + dt
          x1 = x0 + v0 * dt
          v1 = v0 + dvdt * dt
      in (t1,m,x1,v1)

updateTXV2 :: R                 -- dt for stepping
           -> [MState -> Force] -- list of force funcs
           -> MState            -- current state
           -> MState            -- new state
updateTXV2 dt fs = euler1D3 dt (newtonSecond1D2 fs)

statesTXV2 :: R                 -- time step
           -> MState            -- initial state
           -> [MState -> Force] -- list of force funcs
           -> [MState]          -- infinite list of states
statesTXV2 dt tmxv0 fs = iterate (updateTXV2 dt fs) tmxv0

-- assume that dt is the same between adjacent pairs
position1D2 :: [MState]         -- infinite list
            -> Time -> Position  -- position function
position1D2 sts t
    = let (t0,_,_,_) = sts !! 0
          (t1,_,_,_) = sts !! 1
          dt = t1 - t0
          numSteps = abs $ round (t / dt)
          (_,_,x0,_) = sts !! numSteps
      in x0

positionFtxv2 :: R                  -- time step
              -> MState             -- initial state
              -> [MState -> Force]  -- list of force funcs
              -> Time -> Position   -- position function
positionFtxv2 dt tmxv0 fs = position1D2 (statesTXV2 dt tmxv0 fs)

ljSpringForce :: R  -- equilibrium separation of atoms 
              -> R  -- dissociation energy
              -> State1D -> Force
ljSpringForce re de (_,r,_) = (12 * de / re) * ((r / re)**(-13) - (r / re)**(-7))

ljPosition :: R -- equilibrium separation of atoms 
           -> R -- dissociation energy
           -> R -- mass 
           -> R -- coefficient of initial position
           -> Time -> Position
ljPosition re de m r0 = positionFtxv 0.001 m (0,r0 * re,0) [ljSpringForce re de]

ljGraph :: IO ()
ljGraph
    = plotFunc [Title "Position versus time for Lennard-Jones force"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,EPS "plots/15_10_i.eps"
               ,Key Nothing
               ] [0,0.01..2] (ljPosition 1 1 1 1.01)

ljGraph2 :: IO ()
ljGraph2
    = plotFunc [Title "Position versus time for Lennard-Jones force"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,EPS "plots/15_10_ii.eps"
               ,Key Nothing
               ] [0,0.1..100] (ljPosition 1 1 1 5)

pingpongStates1DEC :: [State1D]
pingpongStates1DEC = statesTXVEC 0.1 0.0027 (0,0.1,0) dampedHOForces

instance RealVectorSpace (R,R) where
    (dtdt0, dvdt0) +++ (dtdt1, dvdt1) = (dtdt0 + dtdt1, dvdt0 + dvdt1)
    scale w (dtdt0, dvdt0) = (w * dtdt0, w * dvdt0)

instance Diff (Time,Velocity) (R,R) where
    shift dt (dtdt,dvdt) (t,v)
        = (t + dtdt * dt, v + dvdt * dt)

updateTV' :: R                          -- dt for stepping
          -> Mass
          -> [(Time,Velocity) -> Force] -- list of force funcs
          -> (Time,Velocity)            -- current state
          -> (Time,Velocity)            -- new state
updateTV' dt m fs st0 
    = let deriv st =
            let fNet = sum [f st | f <- fs]
                acc = fNet / m
            in (1 :: R,acc)
      in euler dt deriv st0

forces :: R -> [State1D -> R]
forces mu = [\(_t,x,_v) -> -x
            ,\(_t,x, v) -> mu * (1 - x**2) * v]

vdp :: R -> [(R,R)]
vdp mu = map (\(_,x,v) -> (x,v)) $ take 10000 $
         solver (rungeKutta4 0.01) (newtonSecond1D 1 $ forces mu) (0,2,0)

vdpPhasePlanePlot :: IO ()
vdpPhasePlanePlot = plotPaths [Title "Van der Pol oscillator"
                              ,XLabel "x"
                              ,YLabel "v"
                              ,EPS "plots/VanderPol.eps"
                              ,Key Nothing] ([vdp 0,vdp 2,vdp 4,vdp 6] :: [[(R,R)]])
