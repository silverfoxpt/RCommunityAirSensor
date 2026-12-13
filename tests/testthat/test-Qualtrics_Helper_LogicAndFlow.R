test_that("MQ-U03: replacing matrix rows preserves answers and question-level logic", {
  question <- list(
    QuestionText = "Check connectivity",
    DisplayLogic = list(Type = "BooleanExpression", inPage = FALSE),
    Choices = list("8" = list(Display = "Retired monitor")),
    ChoiceOrder = list("8"),
    Answers = list("5" = list(Display = "Online"), "7" = list(Display = "Offline")),
    AnswerOrder = list("7", "5")
  )
  west_logic <- list(Type = "BooleanExpression", inPage = TRUE)

  updated <- custom_configure_matrix_question_qualtrics(
    question,
    choices = c("1234, PurpleAir, East", "654321, PurpleAir, West"),
    choicesDisplayLogics = list(list(), west_logic),
    answers = c("Yes", "No"),
    changeAnswer = FALSE
  )

  expect_identical(updated$Choices, list(
    "1" = list(Display = "1234, PurpleAir, East"),
    "2" = list(Display = "654321, PurpleAir, West", DisplayLogic = west_logic)
  ))
  expect_identical(updated$ChoiceOrder, list("1", "2"))
  preserved <- c("QuestionText", "DisplayLogic", "Answers", "AnswerOrder")
  expect_identical(updated[preserved], question[preserved])
})

test_that("MQ-U03: recipient display logic tests equality and maps a missing address to zero", {
  expected <- list(
    "0" = list(
      "0" = list(LogicType = "EmbeddedField", LeftOperand = "RecipientEmail",
                 Operator = "EqualTo", RightOperand = "analyst@example.test", Type = "Expression"),
      Type = "If"
    ),
    Type = "BooleanExpression",
    inPage = FALSE
  )

  expect_identical(create_email_logic_qualtrics("analyst@example.test"), expected)
  expected[["0"]][["0"]]$RightOperand <- "0"
  expect_identical(create_email_logic_qualtrics(NA_character_), expected)
})
