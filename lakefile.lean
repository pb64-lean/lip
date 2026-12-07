import Lake
open Lake DSL

package lip where
  version := v!"0.1.0"

@[default_target]
lean_lib Lip where
  srcDir := "lean"

@[default_target]
lean_exe lip where
  srcDir := "cmd/lip"
  root := `Main

lean_exe channels_test where
  srcDir := "lean"
  root := `Test.Channels

lean_exe messages_test where
  srcDir := "lean"
  root := `Test.Messages

lean_exe scheduled_test where
  srcDir := "lean"
  root := `Test.Scheduled
