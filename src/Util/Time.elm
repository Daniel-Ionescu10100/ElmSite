module Util.Time exposing (..)

import Basics -- Import Basics
import Time


type Date
    = Date { year : Int, month : Time.Month, day : Int }


monthToString : Time.Month -> String
monthToString month =
    case month of
        Time.Jan ->
            "Jan"

        Time.Feb ->
            "Feb"

        Time.Mar ->
            "Mar"

        Time.Apr ->
            "Apr"

        Time.May ->
            "May"

        Time.Jun ->
            "Jun"

        Time.Jul ->
            "Jul"

        Time.Aug ->
            "Aug"

        Time.Sep ->
            "Sep"

        Time.Oct ->
            "Oct"

        Time.Nov ->
            "Nov"

        Time.Dec ->
            "Dec"


posixToDate : Time.Zone -> Time.Posix -> Date
posixToDate tz time =
    let
        year =
            Time.toYear tz time

        month =
            Time.toMonth tz time

        day =
            Time.toDay tz time
    in
    Date { year = year, month = month, day = day }


{-| Formats a `Date` instance.

    import Time

    formatDate (Date { year = 2022, month = Time.Apr, day =  4 }) {- ignore -} --> "2022 Apr 04"

    formatDate (Date { year = 2022, month = Time.Jan, day = 12 }) {- ignore -} --> "2022 Jan 12"

-}
formatDate : Date -> String
formatDate (Date date) =
    let
        year =
            String.fromInt date.year

        month =
            monthToString date.month

        day =
            String.fromInt date.day |> String.padLeft 2 '0'
    in
    year ++ " " ++ month ++ " " ++ day


formatTime : Time.Zone -> Time.Posix -> String
formatTime tz time =
    let
        date =
            posixToDate tz time

        hour =
            Time.toHour tz time |> String.fromInt |> String.padLeft 2 '0'

        minute =
            Time.toMinute tz time |> String.fromInt |> String.padLeft 2 '0'
    in
    formatDate date ++ " " ++ hour ++ ":" ++ minute


type alias Duration =
    { seconds : Int
    , minutes : Int
    , hours : Int
    , days : Int
    }


{-|
Calculates the amount of time that passed between two dates.
...
-}
durationBetween : Time.Posix -> Time.Posix -> Maybe Duration
durationBetween t1 t2 =
    let
        millis1 =
            Time.posixToMillis t1

        millis2 =
            Time.posixToMillis t2

        diff =
            millis2 - millis1
    in
    if diff <= 0 then
        Nothing

    else
        let
            totalSeconds =
                diff // 1000

            days =
                totalSeconds // (24 * 60 * 60)

            remainingSecondsAfterDays =
                Basics.modBy (24 * 60 * 60) totalSeconds

            hours =
                remainingSecondsAfterDays // (60 * 60)

            remainingSecondsAfterHours =
                Basics.modBy (60 * 60) remainingSecondsAfterDays

            minutes =
                remainingSecondsAfterHours // 60

            seconds =
                Basics.modBy 60 remainingSecondsAfterHours
        in
        Just { seconds = seconds, minutes = minutes, hours = hours, days = days }


formatDuration : Duration -> String
formatDuration duration =
    let
        parts =
            List.filterMap identity
                [ if duration.days > 0 then
                    Just (String.fromInt duration.days ++ " day" ++ (if duration.days > 1 then
                                                                        "s"
                                                                     else
                                                                        ""
                                                                    )
                         )

                  else
                    Nothing
                , if duration.hours > 0 then
                    Just (String.fromInt duration.hours ++ " hour" ++ (if duration.hours > 1 then
                                                                          "s"
                                                                       else
                                                                          ""
                                                                      )
                         )

                  else
                    Nothing
                , if duration.minutes > 0 then
                    Just (String.fromInt duration.minutes ++ " minute" ++ (if duration.minutes > 1 then
                                                                              "s"
                                                                           else
                                                                              ""
                                                                          )
                         )

                  else
                    Nothing
                , if duration.seconds > 0 then
                    Just (String.fromInt duration.seconds ++ " second" ++ (if duration.seconds > 1 then
                                                                              "s"
                                                                           else
                                                                              ""
                                                                          )
                         )

                  else
                    Nothing
                ]
    in
    case parts of
        [] ->
            "just now"

        _ ->
            String.join " " parts ++ " ago"