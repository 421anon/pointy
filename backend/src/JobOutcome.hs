{-# LANGUAGE OverloadedStrings #-}

module JobOutcome (
    JobOutcome (..),
    TerminalState (..),
    jobOutcome,
    jobTerminalState,
    latestJobIdFor,
    outcomeFromSlurmState,
    outcomeMessage,
    recordSubmittedJob,
    recordTerminalStates,
) where

import RunLedger (
    JobOutcome (..),
    TerminalState (..),
    jobOutcome,
    jobTerminalState,
    latestJobIdFor,
    outcomeFromSlurmState,
    outcomeMessage,
    recordSubmittedJob,
    recordTerminalStates,
 )
