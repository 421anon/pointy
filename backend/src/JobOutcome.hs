{-# LANGUAGE OverloadedStrings #-}

module JobOutcome (
    JobOutcome (..),
    TerminalState (..),
    jobOutcome,
    jobTerminalState,
    latestJobIdFor,
    outcomeDomain,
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
    outcomeDomain,
    outcomeFromSlurmState,
    outcomeMessage,
    recordSubmittedJob,
    recordTerminalStates,
 )
