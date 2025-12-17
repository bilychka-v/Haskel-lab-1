{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}

module Database where

import Control.Monad (void)
import Data.Int (Int64)
import Data.Text (Text)
import Database.PostgreSQL.Simple
  ( Connection
  , Only (Only)
  , execute
  , query
  , query_
  )

import Types
import Data.Time (Day, UTCTime)

------------------------------------------
-- Universal CRUD Interface
------------------------------------------

class Entity a where
  insert     :: Connection -> a -> IO Int64
  update     :: Connection -> a -> IO ()
  findById   :: Connection -> Int -> IO (Maybe a)
  findAll    :: Connection -> IO [a]
  deleteById :: Connection -> Int -> IO ()

------------------------------------------
-- Students
------------------------------------------

instance Entity Student where
  insert conn s = do
    [Only lastId] <- query conn
      "INSERT INTO students (full_name, group_name, year_of_study) \
      \VALUES (?, ?, ?) RETURNING student_id"
      (studentFullName s, studentGroup s, studentYear s)
    pure lastId

  update conn s =
    void $ execute conn
      "UPDATE students SET full_name = ?, group_name = ?, year_of_study = ? \
      \WHERE student_id = ?"
      (studentFullName s, studentGroup s, studentYear s, studentId s)

  findById conn sid = do
    res <- query conn
      "SELECT student_id, full_name, group_name, year_of_study \
      \FROM students WHERE student_id = ?"
      (Only sid)
    pure $ case res of
      [(sid', name, grp, yr)] -> Just $ Student sid' name grp yr
      _                       -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT student_id, full_name, group_name, year_of_study FROM students"
    pure $ map (\(sid', name, grp, yr) -> Student sid' name grp yr) res

  deleteById conn sid =
    void $ execute conn "DELETE FROM students WHERE student_id = ?" (Only sid)

------------------------------------------
-- Teachers
------------------------------------------

instance Entity Teacher where
  insert conn t = do
    [Only lastId] <- query conn
      "INSERT INTO teachers (full_name, position) \
      \VALUES (?, ?) RETURNING teacher_id"
      (teacherFullName t, teacherPosition t)
    pure lastId

  update conn t =
    void $ execute conn
      "UPDATE teachers SET full_name = ?, position = ? \
      \WHERE teacher_id = ?"
      (teacherFullName t, teacherPosition t, teacherId t)

  findById conn tid = do
    res <- query conn
      "SELECT teacher_id, full_name, position \
      \FROM teachers WHERE teacher_id = ?"
      (Only tid)
    pure $ case res of
      [(tid', name, pos)] -> Just $ Teacher tid' name pos
      _                   -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT teacher_id, full_name, position FROM teachers"
    pure $ map (\(tid', name, pos) -> Teacher tid' name pos) res

  deleteById conn tid =
    void $ execute conn "DELETE FROM teachers WHERE teacher_id = ?" (Only tid)

------------------------------------------
-- Topics
------------------------------------------

instance Entity Topic where
  insert conn t = do
    [Only lastId] <- query conn
      "INSERT INTO topics (title, description, teacher_id) \
      \VALUES (?, ?, ?) RETURNING topic_id"
      (topicTitle t, topicDescription t, topicTeacherId t)
    pure lastId

  update conn t =
    void $ execute conn
      "UPDATE topics SET title = ?, description = ?, teacher_id = ? \
      \WHERE topic_id = ?"
      (topicTitle t, topicDescription t, topicTeacherId t, topicId t)

  findById conn tid = do
    res <- query conn
      "SELECT topic_id, title, description, teacher_id \
      \FROM topics WHERE topic_id = ?"
      (Only tid)
    pure $ case res of
      [(tid', ttl, desc, mTeacherId)] -> Just $ Topic tid' ttl desc mTeacherId
      _                               -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT topic_id, title, description, teacher_id FROM topics"
    pure $ map (\(tid', ttl, desc, mTeacherId) -> Topic tid' ttl desc mTeacherId) res

  deleteById conn tid =
    void $ execute conn "DELETE FROM topics WHERE topic_id = ?" (Only tid)

------------------------------------------
-- Schedule
------------------------------------------

instance Entity ScheduleEntry where
  insert conn s = do
    [Only lastId] <- query conn
      "INSERT INTO schedule (student_id, topic_id, planned_date, status) \
      \VALUES (?, ?, ?, ?) RETURNING schedule_id"
      (scheduleStudentId s, scheduleTopicId s,
       scheduleDate s, scheduleStatus s)
    pure lastId

  update conn s =
    void $ execute conn
      "UPDATE schedule SET student_id = ?, topic_id = ?, planned_date = ?, status = ? \
      \WHERE schedule_id = ?"
      (scheduleStudentId s, scheduleTopicId s, scheduleDate s,
       scheduleStatus s, scheduleId s)

  findById conn sid = do
    res <- query conn
      "SELECT schedule_id, student_id, topic_id, planned_date, status \
      \FROM schedule WHERE schedule_id = ?"
      (Only sid)
    pure $ case res of
      [(id', stId, tpId, d, st)] -> Just $ ScheduleEntry id' stId tpId d st
      _                          -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT schedule_id, student_id, topic_id, planned_date, status FROM schedule"
    pure $ map (\(id', stId, tpId, d, st) -> ScheduleEntry id' stId tpId d st) res

  deleteById conn sid =
    void $ execute conn "DELETE FROM schedule WHERE schedule_id = ?" (Only sid)

------------------------------------------
-- Tasks
------------------------------------------

instance Entity Task where
  insert conn t = do
    [Only lastId] <- query conn
      "INSERT INTO tasks (topic_id, description, deadline, is_completed) \
      \VALUES (?, ?, ?, ?) RETURNING task_id"
      (taskTopicId t, taskDescription t, taskDeadline t, taskCompleted t)
    pure lastId

  update conn t =
    void $ execute conn
      "UPDATE tasks SET topic_id = ?, description = ?, deadline = ?, is_completed = ? \
      \WHERE task_id = ?"
      (taskTopicId t, taskDescription t, taskDeadline t,
       taskCompleted t, taskId t)

  findById conn tid = do
    res <- query conn
      "SELECT task_id, topic_id, description, deadline, is_completed \
      \FROM tasks WHERE task_id = ?"
      (Only tid)
    pure $ case res of
      [(id', tpId, desc, dl, comp)] -> Just $ Task id' tpId desc dl comp
      _                             -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT task_id, topic_id, description, deadline, is_completed FROM tasks"
    pure $ map (\(id', tpId, desc, dl, comp) -> Task id' tpId desc dl comp) res

  deleteById conn tid =
    void $ execute conn "DELETE FROM tasks WHERE task_id = ?" (Only tid)

------------------------------------------
-- Materials
------------------------------------------

instance Entity Material where
  insert conn m = do
    [Only lastId] <- query conn
      "INSERT INTO materials (topic_id, title, file_url) \
      \VALUES (?, ?, ?) RETURNING material_id"
      (materialTopicId m, materialTitle m, materialUrl m)
    pure lastId

  update conn m =
    void $ execute conn
      "UPDATE materials SET topic_id = ?, title = ?, file_url = ? \
      \WHERE material_id = ?"
      (materialTopicId m, materialTitle m, materialUrl m, materialId m)

  findById conn mid = do
    res <- query conn
      "SELECT material_id, topic_id, title, file_url \
      \FROM materials WHERE material_id = ?"
      (Only mid)
    pure $ case res of
      [(id', tpId, ttl, url)] -> Just $ Material id' tpId ttl url
      _                       -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT material_id, topic_id, title, file_url FROM materials"
    pure $ map (\(id', tpId, ttl, url) -> Material id' tpId ttl url) res

  deleteById conn mid =
    void $ execute conn "DELETE FROM materials WHERE material_id = ?" (Only mid)

------------------------------------------
-- Questions
------------------------------------------

instance Entity Question where
  insert conn q = do
    [Only lastId] <- query conn
      "INSERT INTO questions (student_id, topic_id, question_text) \
      \VALUES (?, ?, ?) RETURNING question_id"
      (questionStudentId q, questionTopicId q, questionText q)
    pure lastId

  update conn q =
    void $ execute conn
      "UPDATE questions SET student_id = ?, topic_id = ?, question_text = ? \
      \WHERE question_id = ?"
      (questionStudentId q, questionTopicId q, questionText q, questionId q)

  findById conn qid = do
    res <- query conn
      "SELECT question_id, student_id, topic_id, question_text, created_at \
      \FROM questions WHERE question_id = ?"
      (Only qid)
    pure $ case res of
      [(id', stId, tpId, txt, created)] ->
        Just $ Question id' stId tpId txt created
      _ -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT question_id, student_id, topic_id, question_text, created_at FROM questions"
    pure $ map (\(id', stId, tpId, txt, created) ->
                Question id' stId tpId txt created) res

  deleteById conn qid =
    void $ execute conn "DELETE FROM questions WHERE question_id = ?" (Only qid)

------------------------------------------
-- Answers
------------------------------------------

instance Entity Answer where
  insert conn a = do
    [Only lastId] <- query conn
      "INSERT INTO answers (question_id, teacher_id, answer_text) \
      \VALUES (?, ?, ?) RETURNING answer_id"
      (answerQuestionId a, answerTeacherId a, answerText a)
    pure lastId

  update conn a =
    void $ execute conn
      "UPDATE answers SET question_id = ?, teacher_id = ?, answer_text = ? \
      \WHERE answer_id = ?"
      (answerQuestionId a, answerTeacherId a, answerText a, answerId a)

  findById conn aid = do
    res <- query conn
      "SELECT answer_id, question_id, teacher_id, answer_text, created_at \
      \FROM answers WHERE answer_id = ?"
      (Only aid)
    pure $ case res of
      [(id', qId, tId, txt, created)] ->
        Just $ Answer id' qId tId txt created
      _ -> Nothing

  findAll conn = do
    res <- query_ conn
      "SELECT answer_id, question_id, teacher_id, answer_text, created_at FROM answers"
    pure $ map (\(id', qId, tId, txt, created) ->
                Answer id' qId tId txt created) res

  deleteById conn aid =
    void $ execute conn "DELETE FROM answers WHERE answer_id = ?" (Only aid)

------------------------------------------
-- Reports
------------------------------------------

getStudentTopicsReport :: Connection -> IO [StudentTopic]
getStudentTopicsReport conn = do
  res <- query_ conn
    "SELECT s.full_name, t.title, COALESCE(te.full_name, '---') \
    \FROM schedule sc \
    \JOIN students s ON sc.student_id = s.student_id \
    \JOIN topics t   ON sc.topic_id   = t.topic_id \
    \LEFT JOIN teachers te ON t.teacher_id = te.teacher_id \
    \ORDER BY s.full_name, t.title"
  pure $ map (\(sName, tTitle, teName) ->
              StudentTopic sName tTitle teName) res

getOverdueTasksReport :: Connection -> IO [OverdueTask]
getOverdueTasksReport conn = do
  res <- query_ conn
    "SELECT s.full_name, t.title, ta.description, ta.deadline \
    \FROM tasks ta \
    \JOIN topics t   ON ta.topic_id = t.topic_id \
    \JOIN schedule sc ON sc.topic_id = t.topic_id \
    \JOIN students s ON sc.student_id = s.student_id \
    \WHERE ta.is_completed = false AND ta.deadline < CURRENT_DATE \
    \ORDER BY ta.deadline"
  pure $ map (\(sName, tTitle, desc, dl) ->
              OverdueTask sName tTitle desc dl) res

getQuestionsWithAnswersReport :: Connection -> IO [QuestionWithAnswer]
getQuestionsWithAnswersReport conn = do
  res <- query_ conn
    "SELECT s.full_name, t.title, q.question_text, te.full_name, a.answer_text \
    \FROM questions q \
    \JOIN students s ON q.student_id = s.student_id \
    \JOIN topics t   ON q.topic_id   = t.topic_id \
    \LEFT JOIN answers a ON a.question_id = q.question_id \
    \LEFT JOIN teachers te ON a.teacher_id = te.teacher_id \
    \ORDER BY q.created_at"
  pure $ map (\(sName, tTitle, qText, mTName, mAText) ->
              QuestionWithAnswer sName tTitle qText mTName mAText) res
