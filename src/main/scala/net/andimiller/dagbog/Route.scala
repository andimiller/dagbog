package net.andimiller.dagbog

enum Route:
  case Identity
  case SetExtension(ext: String)
  case Custom(f: String => String)

  def apply(path: String): String = this match
    case Identity          => path
    case SetExtension(ext) =>
      val dot = path.lastIndexOf('.')
      if dot >= 0 then s"${path.substring(0, dot)}.$ext"
      else s"$path.$ext"
    case Custom(f)         => f(path)
