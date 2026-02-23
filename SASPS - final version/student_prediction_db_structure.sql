-- MySQL dump 10.13  Distrib 8.0.34, for Win64 (x86_64)
--
-- Host: localhost    Database: student_prediction_db
-- ------------------------------------------------------
-- Server version	8.0.34

/*!40101 SET @OLD_CHARACTER_SET_CLIENT=@@CHARACTER_SET_CLIENT */;
/*!40101 SET @OLD_CHARACTER_SET_RESULTS=@@CHARACTER_SET_RESULTS */;
/*!40101 SET @OLD_COLLATION_CONNECTION=@@COLLATION_CONNECTION */;
/*!50503 SET NAMES utf8 */;
/*!40103 SET @OLD_TIME_ZONE=@@TIME_ZONE */;
/*!40103 SET TIME_ZONE='+00:00' */;
/*!40014 SET @OLD_UNIQUE_CHECKS=@@UNIQUE_CHECKS, UNIQUE_CHECKS=0 */;
/*!40014 SET @OLD_FOREIGN_KEY_CHECKS=@@FOREIGN_KEY_CHECKS, FOREIGN_KEY_CHECKS=0 */;
/*!40101 SET @OLD_SQL_MODE=@@SQL_MODE, SQL_MODE='NO_AUTO_VALUE_ON_ZERO' */;
/*!40111 SET @OLD_SQL_NOTES=@@SQL_NOTES, SQL_NOTES=0 */;

--
-- Table structure for table `departments`
--

DROP TABLE IF EXISTS `departments`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `departments` (
  `department_id` int NOT NULL AUTO_INCREMENT,
  `department_name` varchar(255) NOT NULL,
  PRIMARY KEY (`department_id`)
) ENGINE=InnoDB AUTO_INCREMENT=8 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `departments_db`
--

DROP TABLE IF EXISTS `departments_db`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `departments_db` (
  `department_id` int NOT NULL AUTO_INCREMENT,
  `department_name` varchar(255) NOT NULL,
  PRIMARY KEY (`department_id`)
) ENGINE=InnoDB AUTO_INCREMENT=8 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `ml_models`
--

DROP TABLE IF EXISTS `ml_models`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `ml_models` (
  `model_id` int NOT NULL AUTO_INCREMENT,
  `model_type` varchar(20) NOT NULL,
  `model_name` varchar(100) NOT NULL,
  `model_version` varchar(20) NOT NULL,
  `description` text,
  `model_blob` longblob NOT NULL,
  `created_at` timestamp NULL DEFAULT CURRENT_TIMESTAMP,
  `accuracy` decimal(6,4) DEFAULT NULL,
  `prec` decimal(6,4) DEFAULT NULL,
  `rec` decimal(6,4) DEFAULT NULL,
  `f1` decimal(6,4) DEFAULT NULL,
  `trained_by` int DEFAULT NULL,
  PRIMARY KEY (`model_id`),
  KEY `fk_model_trainer` (`trained_by`),
  CONSTRAINT `fk_model_trainer` FOREIGN KEY (`trained_by`) REFERENCES `users` (`user_id`) ON DELETE SET NULL ON UPDATE CASCADE,
  CONSTRAINT `ml_models_ibfk_1` FOREIGN KEY (`trained_by`) REFERENCES `users` (`user_id`)
) ENGINE=InnoDB AUTO_INCREMENT=8 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `ml_models_db`
--

DROP TABLE IF EXISTS `ml_models_db`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `ml_models_db` (
  `model_id` int NOT NULL AUTO_INCREMENT,
  `model_type` varchar(20) NOT NULL,
  `model_name` varchar(100) NOT NULL,
  `model_version` varchar(20) NOT NULL,
  `description` text,
  `model_blob` longblob NOT NULL,
  `created_at` timestamp NULL DEFAULT CURRENT_TIMESTAMP,
  `accuracy` decimal(6,4) DEFAULT NULL,
  `prec` decimal(6,4) DEFAULT NULL,
  `rec` decimal(6,4) DEFAULT NULL,
  `f1` decimal(6,4) DEFAULT NULL,
  `trained_by` int DEFAULT NULL,
  PRIMARY KEY (`model_id`),
  KEY `fk_model_trainer` (`trained_by`)
) ENGINE=InnoDB AUTO_INCREMENT=33 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `prediction_explanations`
--

DROP TABLE IF EXISTS `prediction_explanations`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `prediction_explanations` (
  `explanation_id` int NOT NULL AUTO_INCREMENT,
  `student_id` varchar(20) NOT NULL,
  `academic_year` int NOT NULL,
  `semester` int NOT NULL,
  `feature_name` varchar(50) NOT NULL,
  `feature_value` varchar(50) DEFAULT NULL,
  `rule_applied` text,
  `impact` enum('INCREASE_RISK','DECREASE_RISK') DEFAULT NULL,
  `model_type` varchar(20) DEFAULT NULL,
  `created_at` timestamp NULL DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY (`explanation_id`),
  KEY `idx_student_term` (`student_id`,`academic_year`,`semester`)
) ENGINE=InnoDB AUTO_INCREMENT=21021 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `predictionlogfile`
--

DROP TABLE IF EXISTS `predictionlogfile`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `predictionlogfile` (
  `prediction_id` int NOT NULL AUTO_INCREMENT,
  `prediction_name` varchar(400) NOT NULL,
  PRIMARY KEY (`prediction_id`)
) ENGINE=InnoDB AUTO_INCREMENT=29 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `predictions`
--

DROP TABLE IF EXISTS `predictions`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `predictions` (
  `prediction_id` int NOT NULL AUTO_INCREMENT,
  `student_id` varchar(50) NOT NULL,
  `academic_year` int NOT NULL,
  `semester` int NOT NULL,
  `program_id` int NOT NULL,
  `department_id` int NOT NULL,
  `gwa_predicted` decimal(5,2) DEFAULT NULL,
  `risk_status` enum('PASS','AT_RISK') NOT NULL,
  `model_version` varchar(50) DEFAULT NULL,
  `created_at` datetime NOT NULL DEFAULT CURRENT_TIMESTAMP,
  `model_type` enum('model1','model2') NOT NULL DEFAULT 'model1',
  PRIMARY KEY (`prediction_id`),
  UNIQUE KEY `uniq_student_term_model` (`student_id`,`academic_year`,`semester`,`model_type`),
  KEY `program_id` (`program_id`),
  KEY `department_id` (`department_id`),
  CONSTRAINT `predictions_ibfk_1` FOREIGN KEY (`student_id`) REFERENCES `students` (`student_id`) ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT `predictions_ibfk_2` FOREIGN KEY (`program_id`) REFERENCES `programs` (`program_id`) ON DELETE CASCADE ON UPDATE CASCADE,
  CONSTRAINT `predictions_ibfk_3` FOREIGN KEY (`department_id`) REFERENCES `departments` (`department_id`) ON DELETE CASCADE ON UPDATE CASCADE
) ENGINE=InnoDB AUTO_INCREMENT=4501 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `programs`
--

DROP TABLE IF EXISTS `programs`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `programs` (
  `program_id` int NOT NULL AUTO_INCREMENT,
  `program_code` varchar(50) NOT NULL,
  `program_name` varchar(255) NOT NULL,
  `department_id` int NOT NULL,
  PRIMARY KEY (`program_id`),
  KEY `department_id` (`department_id`),
  CONSTRAINT `programs_ibfk_1` FOREIGN KEY (`department_id`) REFERENCES `departments` (`department_id`) ON DELETE CASCADE ON UPDATE CASCADE
) ENGINE=InnoDB AUTO_INCREMENT=13 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `programs_db`
--

DROP TABLE IF EXISTS `programs_db`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `programs_db` (
  `program_id` int NOT NULL AUTO_INCREMENT,
  `program_code` varchar(50) NOT NULL,
  `program_name` varchar(255) NOT NULL,
  `department_id` int NOT NULL,
  PRIMARY KEY (`program_id`),
  KEY `department_id` (`department_id`)
) ENGINE=InnoDB AUTO_INCREMENT=13 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `student_history`
--

DROP TABLE IF EXISTS `student_history`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `student_history` (
  `history_id` int NOT NULL AUTO_INCREMENT,
  `student_id` varchar(20) NOT NULL,
  `academic_year` int NOT NULL,
  `semester` int NOT NULL,
  `model_type` varchar(20) NOT NULL,
  `predicted_risk` enum('PASS','AT_RISK') NOT NULL,
  `predicted_gwa` decimal(3,2) DEFAULT NULL,
  `pass_prob` decimal(5,4) DEFAULT NULL,
  PRIMARY KEY (`history_id`),
  UNIQUE KEY `uq_student_period` (`student_id`,`academic_year`,`semester`,`model_type`),
  CONSTRAINT `fk_history_student` FOREIGN KEY (`student_id`) REFERENCES `students` (`student_id`)
) ENGINE=InnoDB AUTO_INCREMENT=4502 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `students`
--

DROP TABLE IF EXISTS `students`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `students` (
  `student_id` varchar(50) NOT NULL,
  `semester` int DEFAULT NULL,
  `academic_year` varchar(20) DEFAULT NULL,
  `year_level` int DEFAULT NULL,
  `admission_test_result` int DEFAULT NULL,
  `program` varchar(50) DEFAULT NULL,
  `age` int DEFAULT NULL,
  `gender` varchar(10) DEFAULT NULL,
  `family_income` int DEFAULT NULL,
  `shs_grade` decimal(5,2) DEFAULT NULL,
  `gwa` decimal(5,2) DEFAULT NULL,
  `attendance_rate` decimal(5,1) DEFAULT NULL,
  `failed_subjects` int DEFAULT 0,
  `cumulative_failures` int DEFAULT 0,
  `gwa_trend` enum('improving','stable','declining') DEFAULT NULL,
  `study_load` enum('full_time','part_time') DEFAULT 'full_time',
  `is_irregular` enum('yes','no') DEFAULT 'no',
  `scholarship_status` enum('scholar','non_scholar') DEFAULT 'non_scholar',
  `academic_success` varchar(10) DEFAULT NULL,
  PRIMARY KEY (`student_id`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Table structure for table `students_cat`
--

DROP TABLE IF EXISTS `students_cat`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `students_cat` (
  `student_id` varchar(20) NOT NULL,
  `semester` enum('1st','2nd') DEFAULT NULL,
  `academic_year` varchar(20) DEFAULT NULL,
  `year_level` enum('1st','2nd','3rd','4th') DEFAULT NULL,
  `admission_test_result` enum('excellent','average','poor') DEFAULT NULL,
  `program` enum('BSED','BIT','BTLED','BSCE','BSCOME','BSCRIM','BSEE','BSME','BSFT','BSHM','BSTM','BSIT') DEFAULT NULL,
  `gender` enum('male','female') DEFAULT NULL,
  `age` enum('young','young_adult','adult') DEFAULT NULL,
  `family_income` enum('low','medium','high') DEFAULT NULL,
  `shs_grade` enum('excellent','average','poor') DEFAULT NULL,
  `gwa` enum('excellent','average','poor') DEFAULT NULL,
  `academic_success` enum('pass','fail') DEFAULT NULL,
  `created_at` timestamp NULL DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY (`student_id`)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Temporary view structure for view `test_view`
--

DROP TABLE IF EXISTS `test_view`;
/*!50001 DROP VIEW IF EXISTS `test_view`*/;
SET @saved_cs_client     = @@character_set_client;
/*!50503 SET character_set_client = utf8mb4 */;
/*!50001 CREATE VIEW `test_view` AS SELECT 
 1 AS `prediction_id`,
 1 AS `student_id`,
 1 AS `program_id`,
 1 AS `department_id`,
 1 AS `gwa_predicted`,
 1 AS `risk_status`,
 1 AS `model_version`,
 1 AS `created_at`,
 1 AS `model_type`*/;
SET character_set_client = @saved_cs_client;

--
-- Table structure for table `users`
--

DROP TABLE IF EXISTS `users`;
/*!40101 SET @saved_cs_client     = @@character_set_client */;
/*!50503 SET character_set_client = utf8mb4 */;
CREATE TABLE `users` (
  `user_id` int NOT NULL AUTO_INCREMENT,
  `name` varchar(255) NOT NULL,
  `email` varchar(255) NOT NULL,
  `password` varchar(255) NOT NULL,
  `role` enum('admin','dean','adviser') NOT NULL,
  `department_id` int DEFAULT NULL,
  `is_active` tinyint(1) NOT NULL DEFAULT '1',
  PRIMARY KEY (`user_id`),
  UNIQUE KEY `email` (`email`),
  KEY `department_id` (`department_id`),
  CONSTRAINT `users_ibfk_1` FOREIGN KEY (`department_id`) REFERENCES `departments` (`department_id`) ON DELETE SET NULL ON UPDATE CASCADE
) ENGINE=InnoDB AUTO_INCREMENT=13 DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_0900_ai_ci;
/*!40101 SET character_set_client = @saved_cs_client */;

--
-- Final view structure for view `test_view`
--

/*!50001 DROP VIEW IF EXISTS `test_view`*/;
/*!50001 SET @saved_cs_client          = @@character_set_client */;
/*!50001 SET @saved_cs_results         = @@character_set_results */;
/*!50001 SET @saved_col_connection     = @@collation_connection */;
/*!50001 SET character_set_client      = utf8mb4 */;
/*!50001 SET character_set_results     = utf8mb4 */;
/*!50001 SET collation_connection      = utf8mb4_0900_ai_ci */;
/*!50001 CREATE ALGORITHM=UNDEFINED */
/*!50013 DEFINER=`root`@`localhost` SQL SECURITY DEFINER */
/*!50001 VIEW `test_view` AS select `predictions`.`prediction_id` AS `prediction_id`,`predictions`.`student_id` AS `student_id`,`predictions`.`program_id` AS `program_id`,`predictions`.`department_id` AS `department_id`,`predictions`.`gwa_predicted` AS `gwa_predicted`,`predictions`.`risk_status` AS `risk_status`,`predictions`.`model_version` AS `model_version`,`predictions`.`created_at` AS `created_at`,`predictions`.`model_type` AS `model_type` from `predictions` */;
/*!50001 SET character_set_client      = @saved_cs_client */;
/*!50001 SET character_set_results     = @saved_cs_results */;
/*!50001 SET collation_connection      = @saved_col_connection */;
/*!40103 SET TIME_ZONE=@OLD_TIME_ZONE */;

/*!40101 SET SQL_MODE=@OLD_SQL_MODE */;
/*!40014 SET FOREIGN_KEY_CHECKS=@OLD_FOREIGN_KEY_CHECKS */;
/*!40014 SET UNIQUE_CHECKS=@OLD_UNIQUE_CHECKS */;
/*!40101 SET CHARACTER_SET_CLIENT=@OLD_CHARACTER_SET_CLIENT */;
/*!40101 SET CHARACTER_SET_RESULTS=@OLD_CHARACTER_SET_RESULTS */;
/*!40101 SET COLLATION_CONNECTION=@OLD_COLLATION_CONNECTION */;
/*!40111 SET SQL_NOTES=@OLD_SQL_NOTES */;

-- Dump completed on 2026-02-23 22:32:30
