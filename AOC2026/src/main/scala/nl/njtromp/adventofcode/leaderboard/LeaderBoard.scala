package nl.njtromp.adventofcode.leaderboard

import io.circe.{Decoder, HCursor}
import io.circe.jawn.decode
import sttp.client4.Response
import sttp.client4.quick.*
import sttp.model.StatusCode
import sttp.model.StatusCode.Ok

import java.io.{File, FileWriter}
import java.time.{Duration, LocalDateTime, Year, ZoneOffset}
import scala.io.Source

object LeaderBoard {
  def unixTime(timeStamp: Int): LocalDateTime =
    LocalDateTime.ofEpochSecond(timeStamp, 0, ZoneOffset.ofHours(1))

  implicit val decodeStar: Decoder[Star] = (c: HCursor) => for {
    starTimeStamp <- c.downField("get_star_ts").as[Int]
    starIndex <- c.downField("star_index").as[Int]
  } yield {
    Star(unixTime(starTimeStamp), starIndex)
  }

  implicit val decodeDay: Decoder[Day] = (c: HCursor) => for {
    star1 <- c.downField("1").as[Star]
    star2 <- c.downField("2").as[Option[Star]]
  } yield {
    Day(star1, star2)
  }

  implicit val decodeMember: Decoder[Member] = (c: HCursor) => for {
    id <- c.downField("id").as[Int]
    lastStar <- c.downField("last_star_ts").as[Int]
    score <- c.downField("local_score").as[Int]
    name <- c.downField("name").as[Option[String]]
    stars <- c.downField("stars").as[Int]
    days <- c.downField("completion_day_level").as[Map[String, Day]]
  } yield {
    val sortedDays = days.toList.sortBy[Int](_._1.toInt).map(_._2)
    Member(id, name.getOrElse("COWARD"), score, stars, unixTime(lastStar), sortedDays)
  }

  implicit val decoreEvent: Decoder[Event] = (c: HCursor) => for {
    startTime <- c.downField("day1_ts").as[Int]
    event <- c.downField("event").as[Int]
    numberOfDays <- c.downField("num_days").as[Int]
    ownerId <- c.downField("owner_id").as[Int]
    members <- c.downField("members").as[Map[String, Member]]
  } yield {
    Event(unixTime(startTime), event, numberOfDays, ownerId, members.filter(_._2.score > 0).values.toList)
  }

  def showLeaderBoard(year: Int, cookie: String): Unit =
    val scoring: Response[String] = quickRequest.get(uri"https://adventofcode.com/$year/leaderboard/private/view/1030938.json")
      .cookie("session", cookie).send()
    if scoring.code == Ok then
      val writer = new FileWriter(new File(getClass.getResource("/leaderboard.json").getFile))
      writer.write(scoring.body)
      writer.close()

    println("Total number of stars.")

    val json = Source.fromInputStream(getClass.getResourceAsStream("/leaderboard.json")).getLines().mkString
    decode[Event](json) match {
      case Left(error) => Console.err.println(error)
      case Right(result) =>
        result.members
          .sortBy[Int](-_.score)
          .foreach(m => println(f"${m.score}%7s : (${m.stars}) ${m.name}"))
    }

    println("Total time for solving part 2 breaks ties.")

    decode[Event](json) match {
      case Left(error) => Console.err.println(error)
      case Right(result) =>
        def delta(d: Day): Option[Long] =
          d.two.map(s => Duration.between(d.one.startTimeStamp, s.startTimeStamp).getSeconds)
        def total(m: Member): Long = m.days.flatMap(delta).sum
        def complete(m: Member): Boolean = m.days.forall(_.two.isDefined)
        result.members
          .sortBy(m => (-m.stars, total(m))) // most stars first; part-2 time only breaks ties
          .foreach { m =>
            val t = total(m)
            val marker = if complete(m) then "" else " (only first star on some day)"
            println(f"${t / 3600}%4d:${t / 60 % 60}%02d:${t % 60}%02d : (${m.stars}) ${m.name}$marker")
          }
    }
}

@main def showLeaderBoard(args: String*): Unit =
  val year = args.headOption match
    case Some(y) if y.matches("\\d{4}") => y.toInt
    case Some(y) => throw IllegalArgumentException(s"Expected a four digit year, got: $y")
    case None => Year.now().getValue
  val source = Source.fromResource(".session.cookie")
  val cookie = try source.mkString.trim finally source.close()
  LeaderBoard.showLeaderBoard(year, cookie)