package lending.db

import java.time.{Instant, LocalDate}

import lending.domain.*

/**
  * Valid rows to start a test from.
  */
object Samples {

  // PostgreSQL keeps microseconds, so whole seconds come back unchanged.
  val at: Instant = Instant.parse("2026-12-01T10:00:00Z")

  def user(email: Email = Email("owner@example.com")): User = User(
    id = UserId.assume(Uuids.next()),
    email = email,
    phone = PhoneE164("+14155550100"),
    passwordHash = PasswordHash("not-a-real-hash"),
    fullName = FullName("Test Owner"),
    role = Role.Applicant,
    ssnHash = None,
    ssnLast4 = None,
    dateOfBirth = None,
    kycStatus = KycStatus.NotStarted,
    createdAt = at
  )

  def business(owner: UserId, ein: Ein = Ein("123456789")): Business = Business(
    id = BusinessId.assume(Uuids.next()),
    ownerUserId = owner,
    name = BusinessName("Test Bakery"),
    ein = ein,
    industry = "food",
    foundedOn = LocalDate.of(2020, 1, 1),
    annualRevenueMinor = PositiveAmount(120_000_000L),
    monthlyRevenueMinor = PositiveAmount(10_000_000L),
    createdAt = at
  )

  def linkedAccount(business: BusinessId, addedAt: Instant = at): LinkedAccount = LinkedAccount(
    id = LinkedAccountId.assume(Uuids.next()),
    businessId = business,
    plaidItemId = PlaidItemId("plaid_test"),
    routingNumber = RoutingNumber("121000358"),
    last4 = Last4("0001"),
    holderName = FullName("Test Owner"),
    addedAt = addedAt
  )

  def application(business: BusinessId, submittedAt: Instant = at): LoanApplication =
    LoanApplication(
      id = ApplicationId.assume(Uuids.next()),
      businessId = business,
      requestedAmount = PositiveAmount(2_000_000L),
      currency = CurrencyCode("USD"),
      requestedTermMonths = TermMonths(12),
      purpose = Body("A new oven"),
      status = ApplicationStatus.Submitted,
      scoreId = None,
      pricedAmount = None,
      pricedTermMonths = None,
      pricedAprBps = None,
      declinedReason = None,
      submittedAt = submittedAt,
      decidedAt = None
    )

  def score(application: ApplicationId, approve: Boolean = true): ScoringResult = ScoringResult(
    id = ScoreId.assume(Uuids.next()),
    applicationId = application,
    model = "test_model",
    score = Score(700),
    pdBps = PdBps(400),
    approve = approve,
    recommendedAmount = PositiveAmount(2_000_000L),
    recommendedTermMonths = TermMonths(12),
    recommendedAprBps = AprBps(1499),
    inputs = ScoringInputs(Some(Score(700)), 83, 10_000_000L, 480_000L, 0, "food"),
    scoredAt = at
  )

}
