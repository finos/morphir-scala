package morphir.knowledge.okf.internal

import kyo.*
import morphir.knowledge.okf.{Profile, ProfileFailure, ProfileHook}

/** Calls code that a caller supplied, so that an exception from it is a value and not the end of the run. */
private[okf] object Guard:

  def run[A](code: => A): Result[String, A] = Result.catching[Throwable](code).mapFailure(describe)

  private def describe(exception: Throwable): String =
    Maybe(exception.getMessage).filter(_.nonEmpty).getOrElse(exception.toString)

  /** What a profile hook contributed, and its failures. */
  final case class Contribution[+A](value: Chunk[A], failures: Chunk[ProfileFailure])

  /**
   * Calls a hook of `profile`. A hook that throws, or whose value is not valid, contributes nothing. `subject` says
   * what the hook was called for.
   */
  def hook[A](profile: Profile, hook: ProfileHook, subject: Maybe[String] = Absent)(
      code: => Result[String, Chunk[A]]
  ): Contribution[A] =
    run(code).flatMap(identity).foldOrThrow(
      value => Contribution(value, Chunk.empty),
      error =>
        val message = subject.map(text => s"for `$text`: $error").getOrElse(error)
        Contribution(Chunk.empty, Chunk(ProfileFailure(nameOf(profile), hook, message)))
    )

  /** The name of a profile, or the name of its class when the profile cannot give one. */
  def nameOf(profile: Profile): String = run(profile.name).getOrElse(profile.getClass.getName)

  /** The first failure of each profile and hook. */
  def once(failures: Chunk[ProfileFailure]): Chunk[ProfileFailure] =
    Chunk.from(failures.distinctBy(failure => (failure.profile, failure.hook)))
