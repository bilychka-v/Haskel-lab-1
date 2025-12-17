{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ScopedTypeVariables #-}

module TestRunner
    ( testAll
    ) where

import Database.PostgreSQL.Simple
import Data.Time (fromGregorian)
import Data.Time.LocalTime (LocalTime, utcToLocalTime, utc)
import Data.Time.Clock (UTCTime, getCurrentTime)

import Database
import Types


--------------------------------------------------------------------------------
-- DB CONNECTION
--------------------------------------------------------------------------------

connectToDB :: IO Connection
connectToDB =
  connectPostgreSQL
    "host=localhost port=5432 user=postgres password=1234567890 dbname=faculty_work"


--------------------------------------------------------------------------------
-- Helpers for output
--------------------------------------------------------------------------------

section :: String -> IO ()
section t = putStrLn ("\n====================\n" <> t <> "\n====================")

step :: String -> IO ()
step t = putStrLn ("→ " <> t)

result :: String -> IO ()
result t = putStrLn ("← " <> t)


--------------------------------------------------------------------------------
-- MAIN TEST RUNNER
--------------------------------------------------------------------------------

testAll :: IO ()
testAll = do
    conn <- connectToDB

    putStrLn "\n===== TEST RUNNER STARTED ====="

    --------------------------------------------------------------------------
    -- 1) STUDENTS
    --------------------------------------------------------------------------
    section "1) STUDENTS"

    let st = Student 0 "Test Student" "IPZ-31" 3

    step "INSERT student"
    stId <- insert conn st
    result ("student_id = " <> show stId)
    print =<< findById @Student conn (fromIntegral stId)

    step "UPDATE student"
    let updatedSt = st { studentId = fromIntegral stId, studentFullName = "Updated Student" }
    update conn updatedSt
    result "updated"
    print =<< findById @Student conn (fromIntegral stId)
    print =<< findById @Student conn (fromIntegral stId)


    --------------------------------------------------------------------------
    -- 2) TEACHERS
    --------------------------------------------------------------------------
    section "2) TEACHERS"

    let tch = Teacher 0 "Dr. Teacher" "Lecturer"

    step "INSERT teacher"
    tchId <- insert conn tch
    result ("teacher_id = " <> show tchId)
    print =<< findById @Teacher conn (fromIntegral tchId)

    step "UPDATE teacher"
    let updatedTeacher = tch { teacherId = fromIntegral tchId, teacherPosition = "Senior Lecturer" }
    update conn updatedTeacher
    result "updated"
    print =<< findById @Teacher conn (fromIntegral tchId)

    step "SELECT all teachers"
    print =<< (findAll conn :: IO [Teacher])


    --------------------------------------------------------------------------
    -- 3) TOPICS
    --------------------------------------------------------------------------
    section "3) TOPICS"

    let tp = Topic 0 "Haskell Basics" "Intro" (Just $ fromIntegral tchId)

    step "INSERT topic"
    tpId <- insert conn tp
    result ("topic_id = " <> show tpId)
    print =<< findById @Topic conn (fromIntegral tpId)

    step "UPDATE topic"
    let updatedTp = tp { topicId = fromIntegral tpId, topicDescription = "Intro to FP" }
    update conn updatedTp
    result "updated"
    print =<< findById @Topic conn (fromIntegral tpId)

    step "SELECT all topics"
    print =<< (findAll conn :: IO [Topic])


    --------------------------------------------------------------------------
    -- 4) MATERIALS
    --------------------------------------------------------------------------
    section "4) MATERIALS"

    let mat = Material 0 (fromIntegral tpId) "Lecture PDF" "http://file.pdf"

    step "INSERT material"
    matId <- insert conn mat
    result ("material_id = " <> show matId)
    print =<< findById @Material conn (fromIntegral matId)

    step "UPDATE material"
    let updatedMat = mat { materialId = fromIntegral matId, materialTitle = "Lecture Slides" }
    update conn updatedMat
    result "updated"
    print =<< findById @Material conn (fromIntegral matId)

    step "SELECT all materials"
    print =<< (findAll conn :: IO [Material])


    --------------------------------------------------------------------------
    -- 5) TASKS
    --------------------------------------------------------------------------
    section "5) TASKS"

    let t = Task 0 (fromIntegral tpId) "Do exercises" (fromGregorian 2025 1 1) False

    step "INSERT task"
    taskId <- insert conn t
    result ("task_id = " <> show taskId)
    print =<< findById @Task conn (fromIntegral taskId)

    step "UPDATE task (set completed)"
    let updatedTask = t { taskId = fromIntegral taskId, taskCompleted = True }
    update conn updatedTask
    result "updated"
    print =<< findById @Task conn (fromIntegral taskId)


    --------------------------------------------------------------------------
    -- 6) QUESTIONS
    --------------------------------------------------------------------------
    section "6) QUESTIONS"

    now <- getCurrentTime
    let q = Question 0 (fromIntegral tchId) (fromIntegral tpId)
                       "What is a Monad?" (localTimeOfUTC now)

    step "INSERT question"
    qId <- insert conn q
    result ("question_id = " <> show qId)
    print =<< findById @Question conn (fromIntegral qId)

    step "UPDATE question"
    let updatedQ = q { questionId = fromIntegral qId, questionText = "Explain Monad" }
    update conn updatedQ
    result "updated"
    print =<< findById @Question conn (fromIntegral qId)


    --------------------------------------------------------------------------
    -- 7) ANSWERS
    --------------------------------------------------------------------------
    section "7) ANSWERS"

    now2 <- getCurrentTime
    let ans = Answer 0 (fromIntegral qId) (fromIntegral tchId)
                       "A pattern." (localTimeOfUTC now2)

    step "INSERT answer"
    aId <- insert conn ans
    result ("answer_id = " <> show aId)
    print =<< findById @Answer conn (fromIntegral aId)

    step "UPDATE answer"
    let updatedAns = ans { answerId = fromIntegral aId, answerText = "A core FP concept" }
    update conn updatedAns
    result "updated"
    print =<< findById @Answer conn (fromIntegral aId)


    --------------------------------------------------------------------------
    -- 8) REPORTS
    --------------------------------------------------------------------------
    section "8) REPORTS"

    step "StudentTopicsReport"
    print =<< getStudentTopicsReport conn

    step "OverdueTasksReport"
    print =<< getOverdueTasksReport conn

    step "QuestionsWithAnswersReport"
    print =<< getQuestionsWithAnswersReport conn


    putStrLn "\n===== TEST RUNNER FINISHED ====="
    close conn



localTimeOfUTC :: UTCTime -> LocalTime
localTimeOfUTC t = utcToLocalTime utc t
