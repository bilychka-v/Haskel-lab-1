-- 1. Students
CREATE TABLE IF NOT EXISTS students (
                                        student_id    SERIAL PRIMARY KEY,
                                        full_name     VARCHAR(255) NOT NULL,
    group_name    VARCHAR(50),
    year_of_study INT
    );

-- 2. Teachers
CREATE TABLE IF NOT EXISTS teachers (
                                        teacher_id SERIAL PRIMARY KEY,
                                        full_name  VARCHAR(255) NOT NULL,
    position   VARCHAR(255)
    );

-- 3. Topics
CREATE TABLE IF NOT EXISTS topics (
                                      topic_id    SERIAL PRIMARY KEY,
                                      title       VARCHAR(255) NOT NULL,
    description TEXT,
    teacher_id  INT REFERENCES teachers(teacher_id)
    );

-- 4. Schedule
CREATE TABLE IF NOT EXISTS schedule (
                                        schedule_id SERIAL PRIMARY KEY,
                                        student_id  INT REFERENCES students(student_id),
    topic_id    INT REFERENCES topics(topic_id),
    planned_date DATE,
    status      VARCHAR(50)
    );

-- 5. Tasks
CREATE TABLE IF NOT EXISTS tasks (
                                     task_id      SERIAL PRIMARY KEY,
                                     topic_id     INT REFERENCES topics(topic_id),
    description  TEXT,
    deadline     DATE,
    is_completed BOOLEAN DEFAULT FALSE
    );

-- 6. Materials
CREATE TABLE IF NOT EXISTS materials (
                                         material_id SERIAL PRIMARY KEY,
                                         topic_id    INT REFERENCES topics(topic_id),
    title       VARCHAR(255),
    file_url    VARCHAR(255)
    );

-- 7. Questions
CREATE TABLE IF NOT EXISTS questions (
                                         question_id   SERIAL PRIMARY KEY,
                                         student_id    INT REFERENCES students(student_id),
    topic_id      INT REFERENCES topics(topic_id),
    question_text TEXT,
    created_at    TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    );

-- 8. Answers
CREATE TABLE IF NOT EXISTS answers (
                                       answer_id   SERIAL PRIMARY KEY,
                                       question_id INT REFERENCES questions(question_id),
    teacher_id  INT REFERENCES teachers(teacher_id),
    answer_text TEXT,
    created_at  TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    );
