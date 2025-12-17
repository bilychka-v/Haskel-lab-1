{-# LANGUAGE DeriveGeneric #-}

module Types where

import Data.Text (Text)
import Data.Time.LocalTime (LocalTime)
import Data.Time (Day)
import GHC.Generics (Generic)


data Student = Student
  { studentId       :: Int
  , studentFullName :: Text
  , studentGroup    :: Text
  , studentYear     :: Int
  } deriving (Show, Eq, Generic)

data Teacher = Teacher
  { teacherId       :: Int
  , teacherFullName :: Text
  , teacherPosition :: Text
  } deriving (Show, Eq, Generic)

data Topic = Topic
  { topicId          :: Int
  , topicTitle       :: Text
  , topicDescription :: Text
  , topicTeacherId   :: Maybe Int
  } deriving (Show, Eq, Generic)

data ScheduleEntry = ScheduleEntry
  { scheduleId        :: Int
  , scheduleStudentId :: Int
  , scheduleTopicId   :: Int
  , scheduleDate      :: Day
  , scheduleStatus    :: Text
  } deriving (Show, Eq, Generic)

data Task = Task
  { taskId          :: Int
  , taskTopicId     :: Int
  , taskDescription :: Text
  , taskDeadline    :: Day
  , taskCompleted   :: Bool
  } deriving (Show, Eq, Generic)

data Material = Material
  { materialId     :: Int
  , materialTopicId :: Int
  , materialTitle  :: Text
  , materialUrl    :: Text
  } deriving (Show, Eq, Generic)

data Question = Question
  { questionId        :: Int
  , questionStudentId :: Int
  , questionTopicId   :: Int
  , questionText      :: Text
  , questionCreatedAt :: LocalTime
  } deriving (Show, Eq)

data Answer = Answer
  { answerId         :: Int
  , answerQuestionId :: Int
  , answerTeacherId  :: Int
  , answerText       :: Text
  , answerCreatedAt  :: LocalTime
  } deriving (Show, Eq)


-- Для звітів

data StudentTopic = StudentTopic
  { stStudentName :: Text
  , stTopicTitle  :: Text
  , stTeacherName :: Text
  } deriving (Show, Eq, Generic)

data OverdueTask = OverdueTask
  { otStudentName     :: Text
  , otTopicTitle      :: Text
  , otTaskDescription :: Text
  , otDeadline        :: Day
  } deriving (Show, Eq, Generic)

data QuestionWithAnswer = QuestionWithAnswer
  { qaStudentName  :: Text
  , qaTopicTitle   :: Text
  , qaQuestionText :: Text
  , qaTeacherName  :: Maybe Text
  , qaAnswerText   :: Maybe Text
  } deriving (Show, Eq, Generic)
