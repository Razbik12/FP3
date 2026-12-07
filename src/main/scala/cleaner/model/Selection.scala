package cleaner.model

enum Selection:
  case Ids(numbers: List[Int])
  case Category(name: String)
  case Rule(id: String)
  case All
  case Clear

  def select(candidates: List[Candidate]): Result[List[Candidate]] =
    this match
      case Ids(numbers) =>
        val available = candidates.map(candidate => candidate.id).toSet
        val unknown = numbers.find(number => !available.contains(number))
        unknown match
          case Some(number) => Left(AppError.UnknownCandidate(number))
          case None =>
            val selected = candidates.filter(candidate => numbers.contains(candidate.id))
            Right(selected)
      case Category(name) =>
        Right(candidates.filter(candidate => candidate.rule.category == name))
      case Rule(id) =>
        Right(candidates.filter(candidate => candidate.rule.id == id))
      case All => Right(candidates)
      case Clear => Right(Nil)
