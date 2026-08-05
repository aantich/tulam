module ClassNames
    ( methodImplementationName
    , methodDispatcherName
    , staticMethodImplementationName
    ) where

import Surface (Name)

-- Compiler-owned names are length-delimited so user and class names cannot
-- create ambiguous concatenations at the backend symbol boundary.
methodImplementationName :: Name -> Name -> Name
methodImplementationName owner method =
    "__method_" ++ show (length owner) ++ "_" ++ owner
        ++ "_" ++ show (length method) ++ "_" ++ method

methodDispatcherName :: Name -> Name
methodDispatcherName method =
    "__dispatch_" ++ show (length method) ++ "_" ++ method

staticMethodImplementationName :: Name -> Name -> Name
staticMethodImplementationName owner method = owner ++ "$" ++ method
