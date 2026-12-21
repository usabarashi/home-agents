{-# LANGUAGE OverloadedStrings #-}

module HomeAgents.Container.Unit
  ( UnitPresence (..)
  , Probe (..)
  , presenceFromProbes
  , runSync
  , unitPresence
  , unitPresenceWith
  , unitPresenceSafeWith
  , UnitLimits (..)
  , unitResourceProperties
  , startUnit
  , buildSnapshot
  , parseUnitShow
  , readUnitSnapshot
  , UnitStopResult (..)
  , stopUnit
  , stopUnitDetailed
  , waitUnitExit
  ) where

import DBus
import DBus.Client
import Data.List (find, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Int (Int32)
import Data.Word (Word8, Word64)
import Text.Printf (printf)
import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)
import System.Exit (ExitCode (..))
import Control.Concurrent (threadDelay)
import Control.Exception (SomeAsyncException, bracket, catch, fromException, throwIO)
import System.Directory (findExecutable)
import HomeAgents.Container.State (UnitSnapshot (..))

data UnitPresence = UnitPresent | UnitAbsent | UnitUnknown deriving (Eq, Show)

data UnitStopResult = UnitStopped | UnitStopAbsent | UnitStopError String deriving (Eq, Show)

data UnitLimits = UnitLimits
  { unitCpuCores :: Int
  , unitMemoryMiB :: Int
  , unitTasksMax :: Word64
  , unitRuntimeMaxSeconds :: Int
  }
  deriving (Eq, Show)

unitResourceProperties :: UnitLimits -> [(String, Word64)]
unitResourceProperties limits =
  [ ("CPUQuotaPerSecUSec", fromIntegral (max 1 (unitCpuCores limits)) * 1000000)
  , ("MemoryMax", fromIntegral (max 1 (unitMemoryMiB limits)) * 1024 * 1024)
  , ("TasksMax", max 1 (unitTasksMax limits))
  , ("RuntimeMaxUSec", fromIntegral (max 1 (unitRuntimeMaxSeconds limits)) * 1000000)
  ]

data Probe = ProbeFound | ProbeMissing | ProbeError deriving (Eq, Show)

presenceFromProbes :: [Probe] -> UnitPresence
presenceFromProbes probes
  | ProbeFound `elem` probes = UnitPresent
  | all (== ProbeMissing) probes = UnitAbsent
  | otherwise = UnitUnknown

runSync :: IO a -> IO (Either String a)
runSync action = (Right <$> action) `catch` \err ->
  case fromException err :: Maybe SomeAsyncException of
    Just _ -> throwIO err
    Nothing -> pure (Left (show err))

unitPresence :: String -> IO UnitPresence
unitPresence unit = either (const UnitUnknown) id <$> unitPresenceSafeWith connectSystem disconnect (\client suffix -> probeUnit client unit suffix) unit

unitPresenceSafeWith :: IO r -> (r -> IO ()) -> (r -> String -> IO Probe) -> String -> IO (Either String UnitPresence)
unitPresenceSafeWith acquire release probe unit = runSync (unitPresenceWith acquire release probe unit)

unitPresenceWith :: IO r -> (r -> IO ()) -> (r -> String -> IO Probe) -> String -> IO UnitPresence
unitPresenceWith acquire release probe _unit = bracket acquire release $ \resource ->
  presenceFromProbes <$> probes resource ["", ".service"]
  where
    probes _ [] = pure []
    probes resource (suffix : rest) = do
      result <- probe resource suffix
      if result == ProbeFound then pure [result] else (result :) <$> probes resource rest

probeUnit :: Client -> String -> String -> IO Probe
probeUnit client unit suffix = do
  reply <- call client $
    (methodCall "/org/freedesktop/systemd1" "org.freedesktop.systemd1.Manager" "GetUnit")
      { methodCallDestination = Just "org.freedesktop.systemd1"
      , methodCallBody = [toVariant (unit <> suffix)]
      }
  pure $ case reply of
    Right _ -> ProbeFound
    Left err
      | methodErrorName err == "org.freedesktop.systemd1.NoSuchUnit" -> ProbeMissing
      | otherwise -> ProbeError

startUnit :: String -> Integer -> UnitLimits -> [String] -> Maybe [String] -> IO (Either String ())
startUnit unit generation limits command stopPost = do
  resolved <- resolveCommand command
  case resolved of
    Left err -> pure (Left err)
    Right argv -> do
      let properties =
            [ ("Description", toVariant ("home-agents " <> unit))
            , ("Type", toVariant ("simple" :: String))
            , ("CollectMode", toVariant ("inactive" :: String))
            , ("KillMode", toVariant ("control-group" :: String))
            , ("Environment", toVariant ["HOME_AGENTS_GENERATION=" <> show generation])
            , ("ExecStart", toVariant [execCommand argv])
            ]
              ++ map (\(name, value) -> (name, toVariant value)) (unitResourceProperties limits)
      case stopPost of
        Nothing -> launch properties
        Just stop -> do
          resolvedStop <- resolveCommand stop
          case resolvedStop of
            Left err -> pure (Left err)
            Right stopArgv -> launch (properties ++ [("ExecStopPost", toVariant [execCommand stopArgv])])
  where
    launch properties = withUnitClient $ \client -> do
      let fullUnit = if '.' `elem` unit then unit else unit <> ".service"
      reply <- call client $
        (methodCall "/org/freedesktop/systemd1" "org.freedesktop.systemd1.Manager" "StartTransientUnit")
          { methodCallDestination = Just "org.freedesktop.systemd1"
          , methodCallBody =
              [ toVariant (fullUnit :: String)
              , toVariant ("replace" :: String)
              , toVariant (properties :: [(String, Variant)])
              , toVariant ([] :: [(String, [(String, Variant)])])
              ]
          }
      pure (either (Left . show) (const (Right ())) reply)

resolveCommand :: [String] -> IO (Either String [String])
resolveCommand [] = pure (Left "empty command")
resolveCommand (path : args)
  | '/' `elem` path = pure (Right (path : args))
  | otherwise = do
      found <- findExecutable path
      pure $ maybe (Left ("command not found: " <> path)) (Right . (: args)) found

execCommand :: [String] -> (String, [String], Bool)
execCommand [] = ("", [], False)
execCommand (path : args) = (path, path : args, False)

waitUnitExit :: String -> IO (Maybe ExitCode)
waitUnitExit unit = go (50 :: Int)
  where
    go 0 = pure Nothing
    go remaining = do
      snapshot <- readUnitSnapshot unit
      case snapshot of
        Right value | not (unitActive value) ->
          pure $ case unitExitStatus value of
            Just 0 -> Just ExitSuccess
            Just code -> Just (ExitFailure code)
            Nothing -> Nothing
        _ -> threadDelay 100000 >> go (remaining - 1)

stopUnit :: String -> IO (Either String ())
stopUnit unit = do
  result <- stopUnitDetailed unit
  pure $ case result of
    UnitStopped -> Right ()
    UnitStopAbsent -> Left "unit stop failed"
    UnitStopError err -> Left err

stopUnitDetailed :: String -> IO UnitStopResult
stopUnitDetailed unit = do
  result <- withUnitClient $ \client -> stopWith client ["", ".service"]
  pure $ case result of
    Right () -> UnitStopped
    Left "unit_absent" -> UnitStopAbsent
    Left err -> UnitStopError err
  where
    stopWith _ [] = pure (Left "unit_absent")
    stopWith client (suffix : rest) = do
      found <- unitPathDetailed client (unit <> suffix)
      case found of
        Left err -> pure (Left err)
        Right Nothing -> stopWith client rest
        Right (Just path) -> do
          reply <- call client $
            (methodCall "/org/freedesktop/systemd1" "org.freedesktop.systemd1.Manager" "StopUnit")
              { methodCallDestination = Just "org.freedesktop.systemd1"
              , methodCallBody = [toVariant (unit <> suffix), toVariant ("replace" :: String)]
              }
          case reply of
            Left err
              | methodErrorName err == "org.freedesktop.systemd1.NoSuchUnit" -> pure (Left "unit_absent")
              | otherwise -> do
                  stopped <- waitInactive client path (20 :: Int)
                  if stopped then pure (Right ()) else pure (Left "unit stop failed")
            Right _ -> do
              stopped <- waitInactive client path (20 :: Int)
              if stopped then pure (Right ()) else pure (Left "unit stop failed")

unitPathDetailed :: Client -> String -> IO (Either String (Maybe ObjectPath))
unitPathDetailed client name = do
  reply <- call client $
    (methodCall "/org/freedesktop/systemd1" "org.freedesktop.systemd1.Manager" "GetUnit")
      { methodCallDestination = Just "org.freedesktop.systemd1"
      , methodCallBody = [toVariant name]
      }
  pure $ case reply of
    Right value -> case methodReturnBody value of
      (item : _) -> maybe (Left "invalid unit path") (Right . Just) (fromVariant item)
      [] -> Left "empty unit response"
    Left err
      | methodErrorName err == "org.freedesktop.systemd1.NoSuchUnit" -> Right Nothing
      | otherwise -> Left (show err)

readUnitSnapshot :: String -> IO (Either String UnitSnapshot)
readUnitSnapshot = readUnitSnapshotFromBus

readUnitSnapshotFromBus :: String -> IO (Either String UnitSnapshot)
readUnitSnapshotFromBus unit = withUnitClient $ \client -> go client ["", ".service"]
  where
    go _ [] = pure (Left "unit snapshot unavailable")
    go client (suffix : rest) = do
      found <- unitPath client (unit <> suffix)
      case found of
        Nothing -> go client rest
        Just path -> do
          value <- readUnitProperties client path
          either (const (go client rest)) (pure . Right) value

withUnitClient :: (Client -> IO (Either String a)) -> IO (Either String a)
withUnitClient action = do
  result <- runSync (bracket connectSystem disconnect action)
  pure (either Left id result)

unitPath :: Client -> String -> IO (Maybe ObjectPath)
unitPath client name = do
  reply <- call client $
    (methodCall "/org/freedesktop/systemd1" "org.freedesktop.systemd1.Manager" "GetUnit")
      { methodCallDestination = Just "org.freedesktop.systemd1"
      , methodCallBody = [toVariant name]
      }
  case reply of
    Right value -> pure $ case methodReturnBody value of
      (item : _) -> fromVariant item
      [] -> Nothing
    Left _ -> pure Nothing

readUnitProperties :: Client -> ObjectPath -> IO (Either String UnitSnapshot)
readUnitProperties client path = do
  unitValues <- getAll client path "org.freedesktop.systemd1.Unit"
  serviceValues <- getAll client path "org.freedesktop.systemd1.Service"
  pure $ case (unitValues, serviceValues) of
    (Right u, Right service) -> buildSnapshot u service
    _ -> Left "unit properties unavailable"

getAll :: Client -> ObjectPath -> InterfaceName -> IO (Either String (Map.Map String Variant))
getAll client path interface = do
  reply <- call client $
    (methodCall path "org.freedesktop.DBus.Properties" "GetAll")
      { methodCallDestination = Just "org.freedesktop.systemd1"
      , methodCallBody = [toVariant interface]
      }
  case reply of
    Right value -> pure $ case methodReturnBody value of
      (item : _) -> maybe (Left "invalid properties") Right (fromVariant item)
      [] -> Left "empty properties"
    Left err -> pure (Left (show err))

buildSnapshot :: Map.Map String Variant -> Map.Map String Variant -> Either String UnitSnapshot
buildSnapshot unitValues serviceValues = do
  activeState <- textProperty unitValues "ActiveState"
  invocation <- invocationProperty unitValues
  environment <- stringListProperty serviceValues "Environment"
  generation <- maybe (Left "missing HOME_AGENTS_GENERATION") Right (generationValue environment)
  pure UnitSnapshot
    { unitGeneration = generation
    , unitInvocation = invocation
    , unitActive = activeState == "active"
    , unitExitStatus = Map.lookup "ExecMainStatus" serviceValues >>= (fromIntegral <$>) . (fromVariant :: Variant -> Maybe Int32)
    }

textProperty :: Map.Map String Variant -> String -> Either String String
textProperty values name = maybe (Left ("missing " <> name)) Right (Map.lookup name values >>= fromVariant)

invocationProperty :: Map.Map String Variant -> Either String String
invocationProperty values = do
  bytes <- maybe (Left "missing InvocationID") Right (Map.lookup "InvocationID" values >>= (fromVariant :: Variant -> Maybe [Word8]))
  pure (concatMap (printf "%02x") bytes)

stringListProperty :: Map.Map String Variant -> String -> Either String [String]
stringListProperty values name = maybe (Left ("missing " <> name)) Right (Map.lookup name values >>= fromVariant)

generationValue :: [String] -> Maybe Integer
generationValue entries = do
  entry <- find ("HOME_AGENTS_GENERATION=" `prefixOf`) entries
  value <- stripPrefix "HOME_AGENTS_GENERATION=" entry
  if not (null value) && all (`elem` ['0' .. '9']) value then readMaybe value else Nothing
  where
    prefixOf prefix value = prefix == take (length prefix) value

waitInactive :: Client -> ObjectPath -> Int -> IO Bool
waitInactive _ _ 0 = pure False
waitInactive client path remaining = do
  values <- getAll client path "org.freedesktop.systemd1.Unit"
  case values of
    Right mapValue -> case Map.lookup "ActiveState" mapValue >>= fromVariant of
      Just ("inactive" :: String) -> pure True
      Just ("failed" :: String) -> pure True
      Just _ -> threadDelay 100000 >> waitInactive client path (remaining - 1)
      Nothing -> pure False
    Left _ -> pure False

parseUnitShow :: String -> Either String UnitSnapshot
parseUnitShow output = do
  generation <- maybe (Left "missing HOME_AGENTS_GENERATION") Right (parseGenerationValue fields)
  invocation <- maybe (Left "missing InvocationID") Right (lookup "InvocationID" fields)
  activeState <- maybe (Left "missing ActiveState") Right (lookup "ActiveState" fields)
  pure
    UnitSnapshot
      { unitGeneration = generation
      , unitInvocation = invocation
      , unitActive = activeState == "active"
      , unitExitStatus = lookup "ExecMainStatus" fields >>= readMaybe
      }
  where
    fields = mapMaybe splitField (lines output)
    splitField line = do
      (key, value) <- splitAtEq line
      pure (key, value)
    splitAtEq line =
      case break (== '=') line of
        (key, '=' : value) -> Just (key, value)
        _ -> Nothing
    parseGenerationValue values = do
      environment <- lookup "Environment" values
      generation <- findGeneration (words environment)
      either (const Nothing) (Just . (read :: String -> Integer)) (parseInteger generation)
    findGeneration entries = do
      entry <- find ("HOME_AGENTS_GENERATION=" `prefixOf`) entries
      stripPrefix "HOME_AGENTS_GENERATION=" entry
    prefixOf prefix value = prefix == take (length prefix) value
    parseInteger :: String -> Either String String
    parseInteger value
      | not (null value) && all (`elem` ['0' .. '9']) value = Right value
      | otherwise = Left "invalid generation"
