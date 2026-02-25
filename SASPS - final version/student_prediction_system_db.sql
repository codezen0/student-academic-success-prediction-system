-- ============================================================
-- student_prediction_system_db.sql
-- Complete Database Schema for SASPS
-- Student Academic Success Prediction System
-- ============================================================
-- 
-- USAGE:
--   1. Open MySQL Workbench or terminal
--   2. Run: source /path/to/student_prediction_system_db.sql
--   OR copy-paste into MySQL Workbench and execute
--
-- This will DROP and re-create all tables. Back up data first!
-- ============================================================

CREATE DATABASE IF NOT EXISTS student_prediction_system_db
  CHARACTER SET utf8mb4
  COLLATE utf8mb4_0900_ai_ci;
USE student_prediction_system_db;

-- ============================================================
-- 1. DEPARTMENTS
-- ============================================================
CREATE TABLE departments (
  department_id   INT NOT NULL AUTO_INCREMENT,
  department_name VARCHAR(255) NOT NULL,
  dept_code       VARCHAR(20)  DEFAULT NULL,
  PRIMARY KEY (department_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 2. PROGRAMS
-- ============================================================
CREATE TABLE programs (
  program_id    INT NOT NULL AUTO_INCREMENT,
  program_code  VARCHAR(50) NOT NULL,
  program_name  VARCHAR(255) NOT NULL,
  department_id INT NOT NULL,
  PRIMARY KEY (program_id),
  KEY idx_programs_dept (department_id),
  CONSTRAINT fk_programs_dept
    FOREIGN KEY (department_id) REFERENCES departments(department_id)
    ON DELETE CASCADE ON UPDATE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 3. USERS (admin, dean, adviser)
-- ============================================================
CREATE TABLE users (
  user_id       INT NOT NULL AUTO_INCREMENT,
  name          VARCHAR(255) NOT NULL,
  email         VARCHAR(255) NOT NULL,
  password      VARCHAR(255) NOT NULL,
  role          ENUM('admin','dean','adviser') NOT NULL,
  department_id INT DEFAULT NULL,
  is_active     TINYINT(1) NOT NULL DEFAULT 1,
  PRIMARY KEY (user_id),
  UNIQUE KEY uq_users_email (email),
  KEY idx_users_dept (department_id),
  CONSTRAINT fk_users_dept
    FOREIGN KEY (department_id) REFERENCES departments(department_id)
    ON DELETE SET NULL ON UPDATE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 4. STUDENTS  (raw / numeric data — one row per student,
--               updated with latest semester attributes)
-- ============================================================
CREATE TABLE students (
  student_id            VARCHAR(50) NOT NULL,
  semester              INT DEFAULT NULL,
  academic_year         VARCHAR(20) DEFAULT NULL,
  year_level            INT DEFAULT NULL,
  program               VARCHAR(50) DEFAULT NULL,
  age                   INT DEFAULT NULL,
  gender                VARCHAR(10) DEFAULT NULL,

  -- Core academic attributes
  gwa                   DECIMAL(5,2)  DEFAULT NULL,
  shs_grade             DECIMAL(5,2)  DEFAULT NULL,
  family_income         INT           DEFAULT NULL,
  admission_test_result INT           DEFAULT NULL,

  -- Newer predictive attributes
  attendance_rate       DECIMAL(5,1)  DEFAULT NULL,
  failed_subjects       INT           DEFAULT 0,
  cumulative_failures   INT           DEFAULT 0,
  gwa_trend             ENUM('improving','stable','declining') DEFAULT NULL,

  -- Status attributes
  study_load            ENUM('full_time','part_time')         DEFAULT 'full_time',
  is_irregular          ENUM('yes','no')                      DEFAULT 'no',
  scholarship_status    ENUM('scholar','non_scholar')         DEFAULT 'non_scholar',

  -- New entry-level profile attributes
  shs_strand            VARCHAR(20)   DEFAULT NULL,
  shs_type              VARCHAR(20)   DEFAULT NULL,
  parent_education      VARCHAR(50)   DEFAULT NULL,
  commute_distance      VARCHAR(20)   DEFAULT NULL,
  is_first_gen          VARCHAR(10)   DEFAULT NULL,

  -- Target variable (latest)
  academic_success      VARCHAR(10)   DEFAULT NULL,

  PRIMARY KEY (student_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 5. STUDENTS_CAT  (categorical version for display)
--    Now includes categorical versions of the newer attributes
-- ============================================================
CREATE TABLE students_cat (
  student_id            VARCHAR(20) NOT NULL,
  semester              ENUM('1st','2nd') DEFAULT NULL,
  academic_year         VARCHAR(20)       DEFAULT NULL,
  year_level            ENUM('1st','2nd','3rd','4th') DEFAULT NULL,
  program               ENUM('BSED','BIT','BTLED','BSCE','BSCOME','BSCRIM',
                             'BSEE','BSME','BSFT','BSHM','BSTM','BSIT') DEFAULT NULL,
  gender                ENUM('male','female')   DEFAULT NULL,
  age                   ENUM('young','young_adult','adult') DEFAULT NULL,

  -- Core (categorical)
  gwa                   ENUM('excellent','average','poor')    DEFAULT NULL,
  shs_grade             ENUM('excellent','average','poor')    DEFAULT NULL,
  family_income         ENUM('low','medium','high')           DEFAULT NULL,
  admission_test_result ENUM('excellent','average','poor')    DEFAULT NULL,

  -- Newer attributes (categorical)
  attendance_rate       ENUM('high','moderate','low')         DEFAULT NULL,
  failed_subjects       ENUM('none','few','many')             DEFAULT NULL,
  gwa_trend             ENUM('improving','stable','declining') DEFAULT NULL,
  study_load            ENUM('full_time','part_time')         DEFAULT NULL,
  is_irregular          ENUM('yes','no')                      DEFAULT NULL,
  scholarship_status    ENUM('scholar','non_scholar')         DEFAULT NULL,

  -- New attributes (categorical)
  shs_strand            ENUM('STEM','ABM','HUMSS','GAS','TVL') DEFAULT NULL,
  shs_type              ENUM('Public','Private')               DEFAULT NULL,
  parent_education      ENUM('Elementary','High School','College Graduate','Post-Graduate') DEFAULT NULL,
  commute_distance      ENUM('Near','Moderate','Far')          DEFAULT NULL,
  is_first_gen          ENUM('Yes','No')                       DEFAULT NULL,

  academic_success      ENUM('pass','fail') DEFAULT NULL,
  created_at            TIMESTAMP DEFAULT CURRENT_TIMESTAMP,

  PRIMARY KEY (student_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 6. ML_MODELS  (serialised trained models)
-- ============================================================
CREATE TABLE ml_models (
  model_id      INT NOT NULL AUTO_INCREMENT,
  model_type    VARCHAR(20)  NOT NULL,
  model_name    VARCHAR(100) NOT NULL,
  model_version VARCHAR(20)  NOT NULL,
  description   TEXT,
  model_blob    LONGBLOB     NOT NULL,
  created_at    TIMESTAMP    DEFAULT CURRENT_TIMESTAMP,
  accuracy      DECIMAL(6,4) DEFAULT NULL,
  prec          DECIMAL(6,4) DEFAULT NULL,
  rec           DECIMAL(6,4) DEFAULT NULL,
  f1            DECIMAL(6,4) DEFAULT NULL,
  trained_by    INT          DEFAULT NULL,
  PRIMARY KEY (model_id),
  KEY idx_ml_trainer (trained_by),
  CONSTRAINT fk_ml_trainer
    FOREIGN KEY (trained_by) REFERENCES users(user_id)
    ON DELETE SET NULL ON UPDATE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 7. PREDICTIONS  (one row per student × term × model)
-- ============================================================
CREATE TABLE predictions (
  prediction_id INT NOT NULL AUTO_INCREMENT,
  student_id    VARCHAR(50) NOT NULL,
  academic_year INT NOT NULL,
  semester      INT NOT NULL,
  program_id    INT NOT NULL,
  department_id INT NOT NULL,
  gwa_predicted DECIMAL(5,2) DEFAULT NULL,
  risk_status   ENUM('PASS','AT_RISK') NOT NULL,
  model_version VARCHAR(50)  DEFAULT NULL,
  created_at    DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  model_type    ENUM('model1','model2') NOT NULL DEFAULT 'model1',
  PRIMARY KEY (prediction_id),
  UNIQUE KEY uq_pred_student_term (student_id, academic_year, semester, model_type),
  KEY idx_pred_program (program_id),
  KEY idx_pred_dept (department_id),
  CONSTRAINT fk_pred_student
    FOREIGN KEY (student_id) REFERENCES students(student_id)
    ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT fk_pred_program
    FOREIGN KEY (program_id) REFERENCES programs(program_id)
    ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT fk_pred_dept
    FOREIGN KEY (department_id) REFERENCES departments(department_id)
    ON DELETE CASCADE ON UPDATE CASCADE
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 8. STUDENT_HISTORY  (prediction results per term)
-- ============================================================
CREATE TABLE student_history (
  history_id     INT NOT NULL AUTO_INCREMENT,
  student_id     VARCHAR(20) NOT NULL,
  academic_year  INT NOT NULL,
  semester       INT NOT NULL,
  model_type     VARCHAR(20) NOT NULL,
  predicted_risk ENUM('PASS','AT_RISK') NOT NULL,
  predicted_gwa  DECIMAL(3,2) DEFAULT NULL,
  pass_prob      DECIMAL(5,4) DEFAULT NULL,
  PRIMARY KEY (history_id),
  UNIQUE KEY uq_hist_student_term (student_id, academic_year, semester, model_type),
  CONSTRAINT fk_hist_student
    FOREIGN KEY (student_id) REFERENCES students(student_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 9. STUDENT_HISTORY_ATTRIBUTES  ★ NEW ★
--    Stores the attribute snapshot at each prediction point
--    so advisers can see what values looked like per semester.
-- ============================================================
CREATE TABLE student_history_attributes (
  attr_id               INT NOT NULL AUTO_INCREMENT,
  student_id            VARCHAR(20) NOT NULL,
  academic_year         INT NOT NULL,
  semester              INT NOT NULL,
  model_type            VARCHAR(20) NOT NULL,

  -- Attribute snapshot at time of prediction
  gwa                   DECIMAL(5,2)  DEFAULT NULL,
  shs_grade             DECIMAL(5,2)  DEFAULT NULL,
  family_income         INT           DEFAULT NULL,
  admission_test_result INT           DEFAULT NULL,
  attendance_rate       DECIMAL(5,1)  DEFAULT NULL,
  failed_subjects       INT           DEFAULT 0,
  cumulative_failures   INT           DEFAULT 0,
  gwa_trend             ENUM('improving','stable','declining') DEFAULT NULL,
  study_load            ENUM('full_time','part_time')          DEFAULT 'full_time',
  is_irregular          ENUM('yes','no')                       DEFAULT 'no',
  scholarship_status    ENUM('scholar','non_scholar')          DEFAULT 'non_scholar',

  -- New entry-level profile attributes
  shs_strand            VARCHAR(20)   DEFAULT NULL,
  shs_type              VARCHAR(20)   DEFAULT NULL,
  parent_education      VARCHAR(50)   DEFAULT NULL,
  commute_distance      VARCHAR(20)   DEFAULT NULL,
  is_first_gen          VARCHAR(10)   DEFAULT NULL,

  PRIMARY KEY (attr_id),
  UNIQUE KEY uq_hist_attr_term (student_id, academic_year, semester, model_type),
  CONSTRAINT fk_hist_attr_student
    FOREIGN KEY (student_id) REFERENCES students(student_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 10. PREDICTION_EXPLANATIONS
--     Per-feature explanations for each prediction
-- ============================================================
CREATE TABLE prediction_explanations (
  explanation_id INT NOT NULL AUTO_INCREMENT,
  student_id     VARCHAR(20)  NOT NULL,
  academic_year  INT NOT NULL,
  semester       INT NOT NULL,
  feature_name   VARCHAR(50)  NOT NULL,
  feature_value  VARCHAR(50)  DEFAULT NULL,
  rule_applied   TEXT,
  impact         ENUM('INCREASE_RISK','DECREASE_RISK') DEFAULT NULL,
  model_type     VARCHAR(20)  DEFAULT NULL,
  created_at     TIMESTAMP    DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY (explanation_id),
  KEY idx_expl_student_term (student_id, academic_year, semester)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 11. PREDICTION LOG FILE
--     Tracks which CSV files have been processed
-- ============================================================
CREATE TABLE predictionlogfile (
  prediction_id   INT NOT NULL AUTO_INCREMENT,
  prediction_name VARCHAR(400) NOT NULL,
  PRIMARY KEY (prediction_id)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4;

-- ============================================================
-- 12. SEED DATA — Departments
-- ============================================================
INSERT INTO departments (department_id, department_name, dept_code) VALUES
  (1, 'College of Education',                          'COE'),
  (2, 'College of Industrial Technology',              'CIT'),
  (3, 'College of Engineering',                        'COEng'),
  (4, 'College of Criminal Justice Education',         'CCJE'),
  (5, 'College of Hospitality and Tourism Management', 'CHTM'),
  (6, 'College of Information Technology',             'CInfoT'),
  (7, 'College of Arts and Sciences',                  'CAS');

-- ============================================================
-- 13. SEED DATA — Programs
-- ============================================================
INSERT INTO programs (program_code, program_name, department_id) VALUES
  ('BSED',   'Bachelor of Secondary Education',                    1),
  ('BTLED',  'Bachelor of Technology and Livelihood Education',     1),
  ('BIT',    'Bachelor of Industrial Technology',                   2),
  ('BSCE',   'Bachelor of Science in Civil Engineering',            3),
  ('BSEE',   'Bachelor of Science in Electrical Engineering',       3),
  ('BSME',   'Bachelor of Science in Mechanical Engineering',       3),
  ('BSCOME', 'Bachelor of Science in Computer Engineering',         3),
  ('BSCRIM', 'Bachelor of Science in Criminology',                  4),
  ('BSHM',   'Bachelor of Science in Hospitality Management',       5),
  ('BSTM',   'Bachelor of Science in Tourism Management',           5),
  ('BSFT',   'Bachelor of Science in Food Technology',              5),
  ('BSIT',   'Bachelor of Science in Information Technology',        6);

-- ============================================================
-- 14. SEED DATA — Users
--     Passwords are plaintext — change to bcrypt in production
-- ============================================================

-- Admin
INSERT INTO users (name, email, password, role, department_id, is_active) VALUES
  ('System Admin', 'admin@sasps.edu', 'admin', 'admin', NULL, 1);

-- Deans (one per department)
INSERT INTO users (name, email, password, role, department_id, is_active) VALUES
  ('Dean - College of Education',                          'dean.coe@sasps.edu',    'dean', 'dean', 1, 1),
  ('Dean - College of Industrial Technology',              'dean.cit@sasps.edu',    'dean', 'dean', 2, 1),
  ('Dean - College of Engineering',                        'dean.coeng@sasps.edu',  'dean', 'dean', 3, 1),
  ('Dean - College of Criminal Justice Education',         'dean.ccje@sasps.edu',   'dean', 'dean', 4, 1),
  ('Dean - College of Hospitality and Tourism Management', 'dean.chtm@sasps.edu',   'dean', 'dean', 5, 1),
  ('Dean - College of Information Technology',             'dean.cinfot@sasps.edu', 'dean', 'dean', 6, 1),
  ('Dean - College of Arts and Sciences',                  'dean.cas@sasps.edu',    'dean', 'dean', 7, 1);

-- Advisers (one per department)
INSERT INTO users (name, email, password, role, department_id, is_active) VALUES
  ('Adviser - College of Education',                          'adviser.coe@sasps.edu',    'adviser', 'adviser', 1, 1),
  ('Adviser - College of Industrial Technology',              'adviser.cit@sasps.edu',    'adviser', 'adviser', 2, 1),
  ('Adviser - College of Engineering',                        'adviser.coeng@sasps.edu',  'adviser', 'adviser', 3, 1),
  ('Adviser - College of Criminal Justice Education',         'adviser.ccje@sasps.edu',   'adviser', 'adviser', 4, 1),
  ('Adviser - College of Hospitality and Tourism Management', 'adviser.chtm@sasps.edu',   'adviser', 'adviser', 5, 1),
  ('Adviser - College of Information Technology',             'adviser.cinfot@sasps.edu', 'adviser', 'adviser', 6, 1),
  ('Adviser - College of Arts and Sciences',                  'adviser.cas@sasps.edu',    'adviser', 'adviser', 7, 1);

-- ============================================================
-- Done!  All tables created with correct datatypes.
-- ============================================================
