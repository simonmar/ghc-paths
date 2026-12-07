import Distribution.Simple

import SetupHooks

main :: IO ()
main = defaultMainWithSetupHooks setupHooks
