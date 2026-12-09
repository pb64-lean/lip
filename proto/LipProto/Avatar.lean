namespace LipProto.Avatar

def palette : Array String := #[
  "#0c5988", "#c74b1a", "#2b7a5b", "#6b4fa3", "#a65f1b", "#2a6f97", "#9b3b5a", "#3f7d20"
]

def colorForUser (userId : Nat) : String :=
  palette[userId % palette.size]!

def initials (fullName : String) : String :=
  let parts := (fullName.trimAscii.toString.splitOn " ").filter (!·.isEmpty)
  let chars := match parts with
    | a :: b :: _ => (a.toList.take 1) ++ (b.toList.take 1)
    | a :: _ => a.toList.take 2
    | [] => ['?']
  (String.ofList chars).toUpper

def imageExtensions : Array String := #[
  ".png", ".jpg", ".jpeg", ".gif", ".webp", ".svg", ".avif"
]

def isImageUrl (url : String) : Bool :=
  let lower := url.toLower
  imageExtensions.any fun ext => (lower.splitOn ext).length > 1

end LipProto.Avatar
