package test

import com.typesafe.config.ConfigFactory

import java.sql.{Connection, Timestamp}
import java.text.SimpleDateFormat
import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime, LocalTime, OffsetDateTime, OffsetTime, ZoneOffset}
import java.util.Date
import org.scalatest.flatspec.{AnyFlatSpec => FlatSpec}
import org.scalatest.matchers.should.Matchers
import org.tresql._
import dto._
import org.mojoz.querease.{FieldFilter, TresqlMetadata, ValidationException, ValidationMessage, ValidationResult}
import org.mojoz.querease.SaveMethod._
import QuereaseTests._
import org.scalatest.BeforeAndAfterAll
import scala.annotation.nowarn


@nowarn("msg=Compiler synthesis of Manifest")
trait QuereaseDbTests extends FlatSpec with Matchers with BeforeAndAfterAll {
  import QuereaseDbTests.{dataPath, clearEnv, commit, loadSampleData, MainDb, ExtraDb, Env, Env2}
  implicit var resources: org.tresql.Resources = null

  def setEnv(db: String): Unit
  def createDbObjects(db: String): Unit
  def isDbAvailable: Boolean = true
  def dbName: String
  /** PostgreSQL timestamptz stores the instant only. The driver returns it with a UTC offset. */
  def timestamptzFromDb(value: OffsetDateTime): OffsetDateTime =
    if (value == null || dbName != "postgresql") value
    else value.withOffsetSameInstant(ZoneOffset.UTC)
  def timestamptzArrFromDb(values: List[OffsetDateTime]): List[OffsetDateTime] =
    if (values == null) null else values.map(timestamptzFromDb)
  /** HSQLDB "time with time zone" defaults to second precision. */
  def timetzFromDb(value: OffsetTime): OffsetTime =
    if (value == null || dbName != "hsqldb") value
    else value.withNano(0)
  def timetzArrFromDb(values: List[OffsetTime]): List[OffsetTime] =
    if (values == null) null else values.map(timetzFromDb)
  def vm(msg: String, params: Any*): ValidationMessage = ValidationMessage(msg, params.toList)
  def interceptedSqlExceptionMessage[B](b: => B): String  = try {
    b
    throw new RuntimeException("Expected message not thrown")
  } catch {
    case ex: TresqlException => ex.getCause.getMessage
    case ex: java.sql.SQLException => ex.getMessage
  }
  override def beforeAll(): Unit = {
    super.beforeAll()
    setEnv(MainDb)
    setEnv(ExtraDb)
    createDbObjects(MainDb)
    createDbObjects(ExtraDb)
    loadSampleData
    resources = Env.withUpdatedExtra(ExtraDb)(_.withConn(Env2.conn)) // XXX detaches from ThreadLocal
  }

  override def afterAll(): Unit = {
    super.afterAll()
    try commit catch { case util.control.NonFatal(_) => } finally clearEnv
  }

  if (isDbAvailable) "querease" should s"compile all queries for $dbName" in {
    qe.compileAllQueries(Set.empty, true, s => (println(s)))
  }

  if (isDbAvailable) "querease" should s"interact with $dbName database properly" in {
    val bank = new BankListRow
    bank.code = "b1"
    bank.name = "Bank 1"
    qe.save(bank)
    bank.code = "b2"
    bank.name = "Bank 2"
    qe.save(bank)
    qe.countAll[BankListRow](null) should be(2)
    qe.get[BankWithAccount1](10000).get.account shouldBe null
    qe.save(qe.get[BankWithAccount1](10000).get) shouldBe 10000
    val b1 = qe.get[BankListRow](10000).get
    b1.name should be("Bank 1")
    val b2 = qe.get[BankListRow](10001).get
    b2.name should be("Bank 2")
    qe.list[BankListRow](null).head.id should be(10001)
    val banks = qe.list[BankListRow](null, orderBy = "id")
    banks(0).id should be(10000)
    banks(0).name should be("Bank 1")
    banks(1).id should be(10001)
    banks(1).code should be("b2")
    banks.size should be(2)
    qe.list[BankListRowWithFilter](null).size should be(1)
    qe.delete(b1)
    val banksAfter = qe.list[BankListRow](null)
    banksAfter.size should be(1)
    val name2 = "Bank 2 updated name"
    b2.name = name2
    qe.save(b2)
    qe.get[BankListRow](10001).get.name should be(name2)
    qe.save(bank)
    qe.save(bank)
    qe.list[BankListRow](null).size should be(3)
    qe.list[BankListRowWithGroup](null).size should be(2)
    val banksHv = qe.list[BankListRowWithHaving](null)
    banksHv.size should be(1)
    banksHv(0).total should be(2)

    val c = new CountryRow
    c.code    = "LV"
    c.code3   = "LVA"
    c.code_n3 = "428"
    c.name    = "LV"
    qe.save(c, forceInsert = true)
    var cq = qe.get[CountryRow]("LV").get
    cq.code       shouldBe c.code
    cq.code3      shouldBe c.code3
    cq.code_n3    shouldBe c.code_n3
    cq.name       shouldBe c.name
    cq.is_active  shouldBe true
    cq.is_eu      shouldBe true

    /* FIXME
    val tat = qe.get[TableAliasTestBank1](10001).get
    tat.code = "b2-upd"
    tat.bk_name = "Bank 2"
    tat.cr_name = "Latvia"
    qe.save(tat)
    cq = qe.get[CountryRow]("LV").get
    cq.code       shouldBe c.code
    cq.name       shouldBe tat.cr_name
    val bu = qe.get[BankListRow](10001).get
    bu.code shouldBe tat.code
    bu.name shouldBe tat.bk_name
    tat.code = "b2"
    tat.bk_name = name2
    qe.save(tat)
    */

    val pr = new Person
    pr.name = "President"
    pr.sex = "M"
    pr.id = b2.id
    val pr_id = qe.save(pr, forceInsert = true)
    b2.president_id = pr_id
    qe.save(b2)
    var tat = qe.get[TableAliasTestBank2](10001).get
    tat.bk_name shouldBe name2
    tat.pr_name shouldBe pr.name
    tat.bk_name = "Bank 2"
    tat.pr_name = "Person"
    qe.save(tat)
    tat = qe.get[TableAliasTestBank2](10001).get
    tat.bk_name shouldBe "Bank 2"
    tat.pr_name shouldBe "Person"
    tat.bk_name = name2
    qe.save(tat)
    b2.president_id = null
    qe.save(b2)
    qe.delete(pr)

    def personInfoString(p: PersonInfo) = {
      import p.{name, surname, sex, mother_name, father_name, children,
        maternal_grandmother, maternal_grandfather, paternal_grandmother, paternal_grandfather}
      def sxName(m: String, f: String) = if (sex == "M") m else f
      def hasInfo(info: String*) = info.filter(_ != null).size > 0
      List(
        List(name, surname).filter(_ != null).mkString(" "),
        if (!hasInfo(father_name, mother_name)) null else
          List(
            Option(father_name).map(_ +
              (if (!hasInfo(paternal_grandfather, paternal_grandmother)) "" else
                List(paternal_grandfather, paternal_grandmother)
                  .filter(_ != null).mkString(" (son of ", " and ", ")"))),
            Option(mother_name).map(_ +
              (if (!hasInfo(maternal_grandfather, maternal_grandmother)) "" else
                List(maternal_grandfather, maternal_grandmother)
                  .filter(_ != null)
                  .mkString(" (daughter of ", " and ", ")"))))
            .flatten
            .mkString(sxName("son of ", "daughter of "), " and ", ""),
        children.map(_.name) match {
          case Nil => null
          case child :: Nil => s"${sxName("father", "mother")} of $child"
          case childList => s"${sxName("father", "mother")} of " + {
            childList.reverse match {
              case last :: other =>
                other.reverse.mkString(", ") + " and " + last
              case _ => sys.error("impossible")
            }
          }
        },if(p.father != null) s"father's full name ${p.father.name} ${p.father.surname}" else null)
        .filter(_ != null)
        .mkString(", ")
    }
    val expected = fileToString(dataPath + "/" + "persons-out.txt")
    val produced = qe.list[PersonInfo](null).map(personInfoString)
      .mkString("", "\n", "\n")
    if (expected != produced)
      toFile(dataPath + "/" + s"persons-out-$dbName-produced.txt", produced)
    expected should be(produced)

    def altToPersonInfo(a: PersonInfoAlt) = {
      val p = new PersonInfo
      p.name = a.name
      p.surname = a.surname
      p.sex = a.sex
      p.mother_name = a.mother_name
      p.father_name = a.father_name
      p.maternal_grandmother = a.maternal_grandmother
      p.maternal_grandfather = a.maternal_grandfather
      p.paternal_grandmother = a.paternal_grandmother
      p.paternal_grandfather = a.paternal_grandfather
      p.children = a.children.map(c => { val n = new PersonName; n.name = c.name; n })
      p.father = if(a.father != null) {val n = new PersonInfoFather; n.name = a.father.name; n.surname = a.father.surname; n}else null
      p
    }
    val producedAlt = qe.list[PersonInfoAlt](null)
      .map(altToPersonInfo).map(personInfoString)
      .mkString("", "\n", "\n")
    if (expected != producedAlt)
      toFile(dataPath + "/" + s"persons-out-$dbName-produced-alt.txt", producedAlt)
    expected should be(producedAlt)

    val siblingsExpected = fileToString(dataPath + "/" + "siblings-out.txt")
    val siblingsProduced =
      qe.list[Siblings](null)
        .map(s => List(s.sibling1, s.sibling2).filter(_ != null).mkString(", "))
        .mkString("", "\n", "\n")
    if (siblingsExpected != siblingsProduced)
      toFile(dataPath + "/" + s"siblings-out-$dbName-produced.txt", siblingsProduced)
    siblingsExpected should be(siblingsProduced)

    val siblingsProducedAlt =
      qe.list[SiblingsAlt](null)
        .map(s => List(s.sibling1, s.sibling2).filter(_ != null).mkString(", "))
        .mkString("", "\n", "\n")
    if (siblingsExpected != siblingsProducedAlt)
      toFile(dataPath + "/" + s"siblings-out-$dbName-produced-alt.txt", siblingsProducedAlt)
    siblingsExpected should be(siblingsProducedAlt)

    val expectedFatherTree = fileToString(dataPath + "/" + "father-tree-out.txt")
    def fatherTreeList(indent: String, ff: List[FatherTree], result: List[String]): List[String] = ff match {
      case Nil => result
      case (person :: tail) =>
        val row = (indent + person.name)
        fatherTreeList(indent, tail,
          fatherTreeList(indent + "  ", person.sons.toList, row :: result))
    }
    val producedFatherTree =
      fatherTreeList("", qe.list[FatherTree](null).toList, Nil)
        .reverse.mkString("\n")
    if (expectedFatherTree != producedFatherTree)
      toFile(dataPath + "/" + s"father-tree-out-$dbName-produced.txt", producedFatherTree)
    expectedFatherTree should be(producedFatherTree)

    val expectedForefathers = fileToString(dataPath + "/" + "forefathers-out.txt")
    val producedForefathers =
      qe.list[WithForefathers](null).toList.flatMap { p => List(
        p.full_name,
        s"  ${p.forefathers.map(_.full_name).mkString(", ")}"
      )}.filterNot(_.trim == "").mkString("\n")
    if (expectedForefathers != producedForefathers)
      toFile(dataPath + "/" + s"forefathers-out-$dbName-produced.txt", producedForefathers)
    expectedForefathers should be(producedForefathers)

    // filter resolver tests with optional bind variable
    qe.countAll[FilterWithResolverTest1](Map.empty) shouldBe 0
    qe.countAll[FilterWithResolverTest1](Map("mother" -> null)) shouldBe 0
    qe.countAll[FilterWithResolverTest1](Map("mother" -> ("Minna" + "Priedīte"))) shouldBe 1
    qe.countAll[FilterWithResolverTest1](Map("mother" -> ("Helēna" + "Stūrīte"))) shouldBe 6
    qe.list    [FilterWithResolverTest1](Map("mother" -> ("Helēna" + "Stūrīte"))).size shouldBe 6
    interceptedSqlExceptionMessage {
      qe.countAll[FilterWithResolverTest1](Map("mother" -> "dada"))
    } shouldBe """Failed to identify value of "mother" (from filter_with_resolver_test_1) - dada"""
    //
    qe.countAll[FilterWithResolverTest4](Map.empty) shouldBe 37
    qe.countAll[FilterWithResolverTest4](Map("mother" -> null)) shouldBe 0
    qe.countAll[FilterWithResolverTest4](Map("mother" -> ("Minna Priedīte (#1)"))) shouldBe 1
    qe.countAll[FilterWithResolverTest4](Map("mother" -> ("Helēna Stūrīte (#1)"))) shouldBe 6
    qe.list    [FilterWithResolverTest4](Map("mother" -> ("Helēna Stūrīte (#1)"))).size shouldBe 6
    interceptedSqlExceptionMessage {
      qe.countAll[FilterWithResolverTest4](Map("mother" -> "dada"))
    } shouldBe """Failed to identify value of "mother" (from filter_with_resolver_test_4) - dada"""

    // filter resolver tests with col expression etc
    qe.countAll[FilterWithResolverTest3A](Map("mother" -> null)) shouldBe 0
    qe.countAll[FilterWithResolverTest3A](Map("mother" -> ("Minna" + "Priedīte"))) shouldBe 1
    qe.countAll[FilterWithResolverTest3A](Map("mother" -> ("Helēna" + "Stūrīte"))) shouldBe 6
    qe.countAll[FilterWithResolverTest3B](Map("mother" -> null)) shouldBe 0
    qe.countAll[FilterWithResolverTest3B](Map("mother" -> ("Minna" + "Priedīte"))) shouldBe 1
    qe.countAll[FilterWithResolverTest3B](Map("mother" -> ("Helēna" + "Stūrīte"))) shouldBe 6

    // resolver tests with optional bind variable
    OptionalParamsResolverTest1.resolve_mother_id(null,       null, null      ) shouldBe -1
    OptionalParamsResolverTest1.resolve_mother_id(null,       null, None      ) shouldBe -1
    OptionalParamsResolverTest1.resolve_mother_id(null,       null, Some(null)) shouldBe  null
    OptionalParamsResolverTest1.resolve_mother_id(null,       null, Some(77)  ) shouldBe  77
    OptionalParamsResolverTest1.resolve_mother_id(null,       null, null      ) shouldBe -1
    OptionalParamsResolverTest1.resolve_mother_id(None,       null, null      ) shouldBe -1
    OptionalParamsResolverTest1.resolve_mother_id(Some(null), null, null      ) shouldBe -1
    OptionalParamsResolverTest1.resolve_mother_id(Some(1000), null, null      ) shouldBe  1000
    OptionalParamsResolverTest1.resolve_mother_id(null,       22,   null      ) shouldBe  22
    OptionalParamsResolverTest1.resolve_mother_id(None,       22,   null      ) shouldBe  22
    OptionalParamsResolverTest1.resolve_mother_id(Some(null), 22,   null      ) shouldBe -1
    OptionalParamsResolverTest1.resolve_mother_id(Some(1000), 22,   null      ) shouldBe  1000

    // resolver test with bind variable from substructure
    val acc = new AccountWithBank
    val accb = new AccountWithBankBank
    val bacNr = "123456789"
    val bacNr2 = "111-222"
    accb.code = "BNP"
    accb.country_code = "FR"
    accb.id = 10001
    acc.bank = accb
    acc.resolve_bank_id shouldBe accb.id
    AccountWithBank.resolve_bank_id(accb) shouldBe accb.id
    acc.billing_account = bacNr
    acc.last_modified = LocalDateTime.now() // new Timestamp(System.currentTimeMillis)
    val accountId = qe.save(acc)
    accountId shouldBe 10004
    qe.get[AccountWithBank](accountId).get.bank.id shouldBe accb.id
    qe.get[BankWithAccount1](10001).get.account.billing_account shouldBe bacNr

    var child = new PersonWithComplexTypeResolvers1
    child.name    = "Some"
    child.surname = "Child"
    child.sex     = "M"
    child.toMap.filter(_._1 matches "^\\w+$").toMap shouldBe
      Map("id" -> null, "name" -> "Some", "surname" -> "Child", "sex" -> "M", "mother" -> null, "father" -> null)
    val childId = qe.save(child)
    childId shouldBe 10005
    child = qe.get[PersonWithComplexTypeResolvers1](childId).get
    child.mother shouldBe null
    child.father shouldBe null
    child.resolve_mother_id shouldBe null
    child.resolve_father_id shouldBe null
    var mother = new PersonWithComplexTypeResolvers1Mother
    mother.name    = "Some"
    mother.surname = "Mother"
    var father = new PersonWithComplexTypeResolvers1Father
    father.name    = "Some"
    father.surname = "Father"
    child.mother = mother
    child.father = father
    interceptedSqlExceptionMessage {
      child.resolve_father_id
    } shouldBe """Failed to identify value of "father" (from person_with_complex_type_resolvers_1) - Some, Father"""
    interceptedSqlExceptionMessage {
      PersonWithComplexTypeResolvers1.resolve_father_id(child.father)
    } shouldBe """Failed to identify value of "father" (from person_with_complex_type_resolvers_1) - Some, Father"""
    val motherId = qe.save(mother)
    motherId shouldBe 10006
    val fatherId = qe.save(father)
    fatherId shouldBe 10007
    PersonWithComplexTypeResolvers1.resolve_mother_id(mother) shouldBe motherId
    PersonWithComplexTypeResolvers1.resolve_father_id(father) shouldBe fatherId
    child.resolve_mother_id shouldBe motherId
    child.resolve_father_id shouldBe fatherId
    qe.save(child) shouldBe childId
    child = qe.get[PersonWithComplexTypeResolvers1](childId).get
    child.mother.surname shouldBe "Mother"
    child.mother.sex     shouldBe "F"
    child.father.surname shouldBe "Father"
    child.father.sex     shouldBe "M"
    child.resolve_mother_id shouldBe motherId
    child.resolve_father_id shouldBe fatherId

    val person9 = new ResolverTestPerson9A
    person9.name = "Some"
    interceptedSqlExceptionMessage {
      person9.resolve_mother_id(surname = "Mother", `type` = "crocodile")
    } shouldBe """Failed to identify value of "mother_id" (from resolver_test_person_9_a) - Some, Mother, crocodile"""
    person9.resolve_mother_id(surname = "Mother", `type` = "person") shouldBe motherId
    interceptedSqlExceptionMessage {
      ResolverTestPerson9A.resolve_mother_id(name = "Some", surname = "Mother", `type` = "crocodile")
    } shouldBe """Failed to identify value of "mother_id" (from resolver_test_person_9_a) - Some, Mother, crocodile"""
    ResolverTestPerson9A.resolve_mother_id("Some", "Mother", "person") shouldBe motherId
    ResolverTestPerson9A.resolve_mother_id(name = "Some", surname = "Mother", `type` = "person") shouldBe motherId
    ResolverTestPerson9B.resolve_mother_id(name = "Some", surname = "Mother", `creative param name` = "person") shouldBe motherId
    ResolverTestPerson9C.resolve_mother_id(name = "Some", surname = "Mother", `creative.param.name` = "person") shouldBe motherId

    qe.countAll[ResolverTestPerson10](Map("name" -> "Alfrēds")) shouldBe 1
    qe.countAll[ResolverTestPerson10](Map("name" -> "Marija" )) shouldBe 2
    ResolverTestPerson10.resolve_id("Alfrēds") shouldBe 1108
    interceptedSqlExceptionMessage {
      ResolverTestPerson10.resolve_id(name = "Marija")
    } shouldBe """Failed to identify value of "id" (from resolver_test_person_10) - Marija"""
    interceptedSqlExceptionMessage {
      ResolverTestPerson11.resolve_id(name = "Alfrēds")
    } shouldBe """Failed to identify value of "id" (from resolver_test_person_11) - Alfrēds"""
    ResolverTestPerson12A.resolve_father_id("Alfrēds", 1) shouldBe 1108
    ResolverTestPerson12B.resolve_father_id("Alfrēds", 1) shouldBe 1108
    interceptedSqlExceptionMessage {
      ResolverTestPerson12B.resolve_father_id("Alfrēds", 0)
    } shouldBe """Failed to identify value of "father" (from resolver_test_person_12_b) - Alfrēds"""
    ResolverTestPerson12C.resolve_father_id("Alfrēds", 1) shouldBe 1108
    interceptedSqlExceptionMessage {
      ResolverTestPerson12C.resolve_father_id("Alfrēds", 0)
    } shouldBe """Failed to identify value of "father" (from resolver_test_person_12_c) - Alfrēds, 0"""

    var child2 = qe.get[PersonWithComplexTypeResolvers2](childId).get
    child2.resolve_father_id(m => m + ("father" -> (m("father").asInstanceOf[Map[String, Any]] ++ Map("is_resolver_disabled" -> false)))) shouldBe fatherId
    interceptedSqlExceptionMessage {
      child2.resolve_father_id(m => m + ("father" -> (m("father").asInstanceOf[Map[String, Any]] ++ Map("is_resolver_disabled" -> true))))
    } shouldBe """Failed to identify value of "father" (from person_with_complex_type_resolvers_2) - Some, Father, true"""
    child2.resolve_father_id(m => m) shouldBe fatherId

    val accountCurrency = new AccountCurrency
    accountCurrency.account_id = accountId
    accountCurrency.currency_code = "EUR"
    qe.save(accountCurrency)

    // dto resolver tests
    PersonChoiceResolverImplied.resolve_id("Guntis Ozols (#2)") shouldBe 1127
    interceptedSqlExceptionMessage {
      PersonChoiceResolverImplied.resolve_id("blah blah")
    } shouldBe """Failed to identify value of "full_name" (from person_choice_resolver_implied) - blah blah"""
    val personChoiceResolverImplied = new PersonChoiceResolverImplied
    personChoiceResolverImplied.full_name = "Andris Ozols (#2)"
    personChoiceResolverImplied.resolve_id shouldBe 1128
    interceptedSqlExceptionMessage {
      personChoiceResolverImplied.full_name = "dada dada"
      personChoiceResolverImplied.resolve_id
    } shouldBe """Failed to identify value of "full_name" (from person_choice_resolver_implied) - dada dada"""
    ResolverTestAccountCurrency1.resolve_account_id(bacNr) shouldBe accountId
    interceptedSqlExceptionMessage {
      ResolverTestAccountCurrency1.resolve_account_id(s"$bacNr-X")
    } shouldBe """Failed to identify value of "account" (from resolver_test_account_currency_1) - 123456789-X"""
    ResolverTestAccountCurrency1.resolve_currency_code("Euro") shouldBe "EUR"
    interceptedSqlExceptionMessage {
      ResolverTestAccountCurrency1.resolve_currency_code("Euro-X")
    } shouldBe """Failed to identify value of "currency_name" (from resolver_test_account_currency_1) - Euro-X"""
    val resolverTestAccountCurrency1 = new ResolverTestAccountCurrency1
    resolverTestAccountCurrency1.account = bacNr
    resolverTestAccountCurrency1.currency_name = "Euro"
    resolverTestAccountCurrency1.resolve_account_id shouldBe accountId
    resolverTestAccountCurrency1.resolve_currency_code shouldBe "EUR"
    resolverTestAccountCurrency1.account += "-Z"
    resolverTestAccountCurrency1.currency_name += "-Z"
    interceptedSqlExceptionMessage {
      resolverTestAccountCurrency1.resolve_account_id
    } shouldBe """Failed to identify value of "account" (from resolver_test_account_currency_1) - 123456789-Z"""
    interceptedSqlExceptionMessage {
      resolverTestAccountCurrency1.resolve_currency_code
    } shouldBe """Failed to identify value of "currency_name" (from resolver_test_account_currency_1) - Euro-Z"""

    // save with children test
    var bankWithAcc = qe.get[BankWithAccounts1](accb.id).get
    bankWithAcc.accounts(0).last_modified = null
    bankWithAcc.toMap shouldBe Map("id" -> accb.id, "code" -> "b2", "name" -> "Bank 2 updated name",
      "accounts" -> List(Map("id" -> accountId, "billing_account" -> bacNr, "last_modified" -> null)))
    bankWithAcc.accounts(0).billing_account = bacNr2
    qe.save(bankWithAcc) // child update
    qe.get[AccountWithBank](accountId).get.bank.id shouldBe accb.id
    qe.get[AccountWithBank](accountId).get.billing_account shouldBe bacNr2
    bankWithAcc = qe.get[BankWithAccounts1](accb.id).get
    bankWithAcc.accounts(0).last_modified = null
    bankWithAcc.toMap shouldBe Map("id" -> accb.id, "code" -> "b2", "name" -> "Bank 2 updated name",
      "accounts" -> List(Map("id" -> accountId, "billing_account" -> bacNr2, "last_modified" -> null)))
    bankWithAcc.accounts(0).billing_account = bacNr
    qe.save(bankWithAcc) // child update
    val acc2 = new BankWithAccounts1Accounts
    acc2.billing_account = bacNr2
    bankWithAcc.accounts = acc2 :: bankWithAcc.accounts
    qe.save(bankWithAcc) // child add
    qe.countAll[AccountWithBank](Map("bank_id" -> accb.id)) shouldBe 2
    bankWithAcc = qe.get[BankWithAccounts1](accb.id).get
    bankWithAcc.accounts = bankWithAcc.accounts.reverse.tail
    qe.save(bankWithAcc) // child delete
    qe.countAll[AccountWithBank](Map("bank_id" -> accb.id)) shouldBe 1
    bankWithAcc = qe.get[BankWithAccounts1](accb.id).get
    bankWithAcc.accounts(0).last_modified = null
    bankWithAcc.toMap shouldBe Map("id" -> accb.id, "code" -> "b2", "name" -> "Bank 2 updated name",
      "accounts" -> List(Map("id" -> accountId, "billing_account" -> bacNr, "last_modified" -> null)))

    // save with lookup tests
    var accwb2 = qe.get[AccountWithBank2](accountId).get
    accwb2.toMap shouldBe Map("id" -> accountId, "billing_account" -> bacNr,
      "bank" -> Map("id" -> accb.id, "code" -> "b2", "country_code" -> null))
    accwb2.billing_account = bacNr2
    accwb2.bank.code = "b2-upd"
    qe.save(accwb2)
    accwb2 = qe.get[AccountWithBank2](accountId).get
    accwb2.toMap shouldBe Map("id" -> accountId, "billing_account" -> bacNr2,
      "bank" -> Map("id" -> accb.id, "code" -> "b2-upd", "country_code" -> null))
    // save with lookup tests - auto-resolve ambiguity from alias
    var pwp = new PersonWithParents1
    pwp.name = "With"
    pwp.surname = "Parents"
    pwp.sex = "M"
    pwp.father = new PersonWithParents1Father
    pwp.father.name = "Father-With"
    pwp.father.surname = "Child"
    pwp.mother = new PersonWithParents1Mother
    pwp.mother.name = "Mother-With"
    pwp.mother.surname = "Child"
    val pwpId = qe.save(pwp)
    pwp = qe.get[PersonWithParents1](pwpId).get
    val pwpMotherId = pwp.mother.id
    val pwpFatherId = pwp.father.id
    pwp.mother.name shouldBe "Mother-With"
    pwp.mother.name = "Mother-With-Upd"
    qe.save(pwp)
    pwp = qe.get[PersonWithParents1](pwpId).get
    pwpMotherId shouldBe pwp.mother.id
    pwpFatherId shouldBe pwp.father.id
    pwp.mother.name shouldBe "Mother-With-Upd"
    pwp.father = null
    qe.save(pwp)
    qe.get[Person](pwpId).get.mother_id shouldBe pwpMotherId
    qe.get[Person](pwpId).get.father_id shouldBe null

    // single child save test
    val bwa1 = qe.get[BankWithAccount1](accb.id).get
    val bwa1a = bwa1.account
    Query("-account_currency[account_id = ?]", bwa1a.id)
    bwa1a.billing_account shouldBe bacNr2
    bwa1a.billing_account = bacNr
    qe.save(bwa1)
    qe.get[BankWithAccount1](accb.id).get.account.billing_account shouldBe bacNr
    bwa1.account = null
    qe.save(bwa1)
    qe.get[BankWithAccount1](accb.id).get.account shouldBe null
    bwa1.account = bwa1a
    bwa1a.billing_account = bacNr2
    qe.save(bwa1)
    qe.get[BankWithAccount1](accb.id).get.account.billing_account shouldBe bacNr2

    // no-id test
    val noid = new NoidTest
    noid.id = 0
    noid.nm = "name"
    qe.get[NoidTest](0).map(_.toMap).orNull shouldBe null
    qe.save(noid, forceInsert = true)
    qe.get[NoidTest](0).map(_.toMap).orNull shouldBe Map("id" -> 0, "nm" -> "name")
    noid.id = 1
    qe.save(noid, forceInsert = true)
    qe.get[NoidTest](1).map(_.toMap).orNull shouldBe Map("id" -> 1, "nm" -> "name")
    qe.list[NoidTest](null).map(_.toMap) shouldBe List(
      Map("id" -> 0, "nm" -> "name"),
      Map("id" -> 1, "nm" -> "name"),
    )
    noid.nm = "updated name"
    qe.save(noid)
    qe.get[NoidTest](1).map(_.toMap).orNull shouldBe Map("id" -> 1, "nm" -> "updated name")
    qe.list[NoidTest](null).map(_.toMap) shouldBe List(
      Map("id" -> 0, "nm" -> "name"),
      Map("id" -> 1, "nm" -> "updated name"),
    )
    qe.delete(noid)
    qe.get[NoidTest](1).map(_.toMap).orNull shouldBe null
    qe.list[NoidTest](null).map(_.toMap) shouldBe List(
      Map("id" -> 0, "nm" -> "name"),
    )
    noid.id = null
    noid.nm = "name"
    val noid_1 = qe.save(noid)
    qe.get[NoidTest](noid_1).map(_.toMap).orNull shouldBe Map("id" -> noid_1, "nm" -> "name")
    noid.id = noid_1
    noid.nm = "updated name"
    qe.save(noid)
    qe.list[NoidTest](null).map(_.toMap) shouldBe List(
      Map("id" -> 0,      "nm" -> "name"),
      Map("id" -> noid_1, "nm" -> "updated name"),
    )
    noid.id = 0
    qe.delete(noid)
    noid.id = noid_1
    qe.delete(noid)
    qe.list[NoidTest](null).map(_.toMap) shouldBe Nil

    // no-id test 2
    val noid2 = new NoidTest2
    noid2.no_id = 0
    noid2.no_nm = "name"
    qe.get[NoidTest2](0).map(_.toMap).orNull shouldBe null
    qe.save(noid2, forceInsert = true)
    qe.get[NoidTest2](0).map(_.toMap).orNull shouldBe Map("no_id" -> 0, "no_nm" -> "name")
    noid2.no_id = 1
    qe.save(noid2, forceInsert = true)
    qe.get[NoidTest2](1).map(_.toMap).orNull shouldBe Map("no_id" -> 1, "no_nm" -> "name")
    qe.list[NoidTest2](null).map(_.toMap) shouldBe List(
      Map("no_id" -> 0, "no_nm" -> "name"),
      Map("no_id" -> 1, "no_nm" -> "name"),
    )
    noid2.no_nm = "updated name"
    qe.save(noid2)
    qe.get[NoidTest2](1).map(_.toMap).orNull shouldBe Map("no_id" -> 1, "no_nm" -> "updated name")
    qe.list[NoidTest2](null).map(_.toMap) shouldBe List(
      Map("no_id" -> 0, "no_nm" -> "name"),
      Map("no_id" -> 1, "no_nm" -> "updated name"),
    )
    qe.delete(noid2)
    qe.get[NoidTest2](1).map(_.toMap).orNull shouldBe null
    qe.list[NoidTest2](null).map(_.toMap) shouldBe List(
      Map("no_id" -> 0, "no_nm" -> "name"),
    )
    noid2.no_id = null
    noid2.no_nm = "name"
    val noid2_1 = qe.save(noid2)
    qe.get[NoidTest2](noid2_1).map(_.toMap).orNull shouldBe Map("no_id" -> noid2_1, "no_nm" -> "name")
    noid2.no_id = noid2_1
    noid2.no_nm = "updated name"
    qe.save(noid2)
    qe.list[NoidTest2](null).map(_.toMap) shouldBe List(
      Map("no_id" -> 0,       "no_nm" -> "name"),
      Map("no_id" -> noid2_1, "no_nm" -> "updated name"),
    )
    qe.get[NoidTest2](0).map(_.toMap).orNull       shouldBe Map("no_id" -> 0,       "no_nm" -> "name")
    qe.get[NoidTest2](noid2_1).map(_.toMap).orNull shouldBe Map("no_id" -> noid2_1, "no_nm" -> "updated name")
    noid2.no_id = 0
    qe.delete(noid2)
    noid2.no_id = noid2_1
    qe.delete(noid2)
    qe.list[NoidTest2](null).map(_.toMap) shouldBe Nil

    var multiTest       = new SaveToMultiTest01
    multiTest.name      = "Multitest"
    multiTest.password  = "demo"
    val multiTestId = qe.save(multiTest)

    multiTest = qe.get[SaveToMultiTest01](multiTestId).get
    multiTest.id        shouldBe multiTestId
    multiTest.name      shouldBe "Multitest"
    multiTest.password  shouldBe "demo"

    multiTest.name      = "Multitest2"
    multiTest.password  = "demo2"
    qe.save(multiTest)

    multiTest = qe.get[SaveToMultiTest01](multiTestId).get
    multiTest.id        shouldBe multiTestId
    multiTest.name      shouldBe "Multitest2"
    multiTest.password  shouldBe "demo2"

    // save extra props test - to be remvoed
    val saveExtra      = new SaveExtraPropsTest01
    val saveExtraId    = qe.save(saveExtra, extraPropsToSave = Map("person_id" -> multiTest.id))
    Query("sys_user[id = ?] {person_id}", saveExtraId).unique[Long] shouldBe multiTest.id
    Query("sys_user[id = ?] {password}", saveExtraId).unique[String] shouldBe null
    saveExtra.id = saveExtraId
    qe.save(saveExtra, extraPropsToSave = Map("password" -> "demo3"))
    Query("sys_user[id = ?] {password}", saveExtraId).unique[String] shouldBe "demo3"

    // recursive structure save test - lookup
    var childRt1  = new PersonRecursiveTest1
    childRt1.name     = "Some"
    childRt1.surname  = "Child-Rt1"
    childRt1.sex      = "M"
    var motherRt1 = new PersonRecursiveTest1
    motherRt1.name    = "Some"
    motherRt1.surname = "Mother-Rt1"
    motherRt1.sex     = "F"
    childRt1.mother   = motherRt1
    val childRt1Id = qe.save(childRt1)
    childRt1 = qe.get[PersonRecursiveTest1](childRt1Id).get
    childRt1.name     shouldBe "Some"
    childRt1.surname  shouldBe "Child-Rt1"
    childRt1.sex      shouldBe "M"
    childRt1.mother.name    shouldBe "Some"
    childRt1.mother.surname shouldBe "Mother-Rt1"
    childRt1.mother.sex     shouldBe "F"

    // recursive structure save test - children
    var childRt2a = new PersonRecursiveTest2
    childRt2a.name    = "Some"
    childRt2a.surname = "Child-Rt2a"
    childRt2a.sex     = "M"
    var childRt2b = new PersonRecursiveTest2
    childRt2b.name    = "Some"
    childRt2b.surname = "Child-Rt2b"
    childRt2b.sex     = "F"
    var motherRt2 = new PersonRecursiveTest2
    motherRt2.name    = "Some"
    motherRt2.surname = "Mother-Rt2"
    motherRt2.sex     = "F"
    motherRt2.children = List(childRt2a, childRt2b)
    val motherRt2Id = qe.save(motherRt2)
    motherRt2 = qe.get[PersonRecursiveTest2](motherRt2Id).get
    motherRt2.name     shouldBe "Some"
    motherRt2.surname  shouldBe "Mother-Rt2"
    motherRt2.sex      shouldBe "F"
    motherRt2.children.size shouldBe 2
    motherRt2.children(0).name    shouldBe "Some"
    motherRt2.children(0).surname shouldBe "Child-Rt2a"
    motherRt2.children(0).sex     shouldBe "M"
    motherRt2.children(1).name    shouldBe "Some"
    motherRt2.children(1).surname shouldBe "Child-Rt2b"
    motherRt2.children(1).sex     shouldBe "F"
  }

  if (isDbAvailable) it should s"include filter from referenced view" in {
    qe.get[FilterRefTest1](1127).get.son_count            shouldBe  0
    qe.get[FilterRefTest1](1127).get.daughter_count       shouldBe  2
    qe.get[FilterRefTest2](1127).get.global_male_count    shouldBe  24
    qe.get[FilterRefTest2](1127).get.global_female_count  shouldBe  25
    qe.countAll[Person](Map.empty)                        shouldBe (24 + 25)
  }

  if (isDbAvailable) it should s"validate in $dbName properly" in {
    Query("+validation_names {code = 'A2', name = 'X'}")
    val dto = new ValidationsTest

    dto.integer_column = 3
    intercept[ValidationException] {
      qe.save(dto)
    }.details should be(List(ValidationResult(Nil,
      List(vm("integer_column should be greater than 5 but is 3", "gt", 3),
        vm("integer_column should be greater than 10 but is 3", null, null),
        vm("name_col value must be in view validation_names. Instead - ''", null, null),
        vm("""Requirement failed: ":name_col::text != null & 'a' != 'b'"""", null, null),
      )
    )))

    dto.integer_column = 7
    dto.name_col = "A2 - Y"
    intercept[ValidationException] {
      qe.save(dto)
    }.details should be(List(ValidationResult(Nil,
      List(vm("integer_column should be greater than 10 but is 7", null, null),
        vm("name_col value must be in view validation_names. Instead - 'A2 - Y'", null, null))
    )))

    dto.integer_column = 11
    dto.name_col = "A2 - X"
    qe.save(dto)

    dto.integer_column = 13
    val ex = intercept[ValidationException] {
      qe.save(dto)
    }
    ex.details should be(List(ValidationResult(Nil,
      List(vm("integer_column should be less than 12 but is 13", null, null))
    )))
    ex.getMessage shouldBe "integer_column should be less than 12 but is 13"

    dto.integer_column = 11
    val ch11 = new ValidationsTestChild1
    ch11.integer_column = 0
    val ch12 = new ValidationsTestChild1
    ch12.integer_column = 1
    val ch21 = new ValidationsTestChild2
    ch21.integer_column = 0
    val ch22 = new ValidationsTestChild2
    ch22.integer_column = 1
    dto.children1 = List(ch11, ch12)
    dto.children2 = List(ch21, ch22)
    intercept[ValidationException] {
      qe.save(dto)
    }.details should be(
      List(ValidationResult(List("children1", 0), List(vm("child1 integer_column should be greater than 1 but is 0"))),
        ValidationResult(List("children1", 1), List(vm("child1 integer_column should be greater than 1 but is 1"))),
        ValidationResult(List("children2", 0), List(vm("child2 integer_column should be greater than 2 and parent must be greater than 3 but is 0,11"))),
        ValidationResult(List("children2", 1), List(vm("child2 integer_column should be greater than 2 and parent must be greater than 3 but is 1,11"))))
    )

    dto.integer_column = 0
    intercept[ValidationException] {
      qe.save(dto)
    }.details should be(
      List(ValidationResult(Nil, List(vm("integer_column should be greater than 5 but is 0", "gt", 0),
        vm("integer_column should be greater than 10 but is 0", null, null),
        vm("Children integer_column field sum must be less than parent's integer_column value. Instead - 0 < 2", null, null))),
        ValidationResult(List("children1", 0), List(vm("child1 integer_column should be greater than 1 but is 0"))),
        ValidationResult(List("children1", 1), List(vm("child1 integer_column should be greater than 1 but is 1"))),
        ValidationResult(List("children2", 0), List(vm("child2 integer_column should be greater than 2 and parent must be greater than 3 but is 0,0"))),
        ValidationResult(List("children2", 1), List(vm("child2 integer_column should be greater than 2 and parent must be greater than 3 but is 1,0"))))
    )

    dto.integer_column = 11
    dto.children1(0).integer_column = 2
    dto.children1(1).integer_column = 2
    dto.children2(0).integer_column = 3
    dto.children2(1).integer_column = 3
    qe.save(dto)

    dto.integer_column = 11
    dto.children1(0).integer_column = 1
    dto.children2(1).integer_column = 2
    intercept[ValidationException] {
      qe.save(dto)
    }.details should be(
      List(ValidationResult(List("children1", 0), List(vm("child1 integer_column should be greater than 1 but is 1"))),
        ValidationResult(List("children2", 1), List(vm("child2 integer_column should be greater than 2 and parent must be greater than 3 but is 2,11"))))
    )
  }
  if (isDbAvailable) it should s"support multiple schemas in $dbName" in {
    val personCount = Query("person{count(*)}").unique[Int]
    val carCount    = Query("car_schema.person_car{count(*)}").unique[Int]
    ((1 to 10).map(i => f"person_and_car_$i%02d") ++
     (1 to 10).map(i => f"car_and_person_$i%02d")
    ) foreach { viewName =>
      val viewDef   = qe.viewDef(viewName)
      val (q, p)    = qe.queryStringAndParams(viewDef, Map.empty)
      try {
        val values  = Query(q, p).toListOfMaps
        val expectedSize = if (viewName startsWith "person") personCount + carCount - 1 else carCount
        values.size shouldBe expectedSize
        values.find(v => (v - "id") == Map("name" -> "Guntis", "car_name" -> "Tesla")).isDefined shouldBe true
      } catch {
        case util.control.NonFatal(ex) =>
          throw new RuntimeException(s"Schema support test failed for $viewName. Query string: $q", ex)
      }
    }
  }
  if (isDbAvailable) it should s"support child auto-join to column in table with schema in $dbName" in {
    val viewDef   = qe.viewDef("guideline")
    val (q, p)    = qe.queryStringAndParams(viewDef, Map.empty)
    try {
      Query(q, p).toListOfMaps shouldBe List(
        Map(
          "id" -> 1,
          "description" -> "d1",
          "category" -> "diagnosis",
          "criteria" -> List(
            Map("id" -> 11, "decimal_value" -> 111),
            Map("id" -> 12, "decimal_value" -> 121),
          ),
        ),
        Map(
          "id" -> 2,
          "description" -> "d2",
          "category" -> "treatment",
          "criteria" -> List(
            Map("id" -> 21, "decimal_value" -> 212),
          ),
        ),
      )
    } catch {
      case util.control.NonFatal(ex) =>
        throw new RuntimeException(s"Schema support test failed for guideline. Query string: $q", ex)
    }
  }
  if (isDbAvailable) it should s"support multi-db views in $dbName" in {
    val personCount = Query("person[id < 2000]{count(*)}").unique[Int]
    def isNameSurnameEqFullName(p1: Map[String, Any], p2: Map[String, Any]) =
      List(p1.getOrElse("name", "?"), p1.getOrElse("surname", "?")).mkString(" ") == p2.getOrElse("full_name", "??")
    def isSamePersonFromDifferentDatabases(p1: Map[String, Any], p2: Map[String, Any]) =
      isNameSurnameEqFullName(p1, p2) ||
      isNameSurnameEqFullName(p2, p1)
    def hasSamePersonFromDifferentDatabases(v: Map[String, Any]) = isSamePersonFromDifferentDatabases(
      v,
      v.getOrElse("other_db_person", Nil).asInstanceOf[List[Map[String, Any]]].headOption.getOrElse(Map.empty)
    )
    ((1 to 2).map(i => f"person_from_multiple_db_$i%d")) foreach { viewName =>
      val viewDef   = qe.viewDef(viewName)
      val (q, p)    = qe.queryStringAndParams(viewDef, Map.empty)
      try {
        val values  = Query(q, p).toListOfMaps
        val expectedSize = personCount
        values.size shouldBe expectedSize
        values.find(hasSamePersonFromDifferentDatabases).isDefined shouldBe true
        values.count(hasSamePersonFromDifferentDatabases) should be < personCount
      } catch {
        case util.control.NonFatal(ex) =>
          throw new RuntimeException(s"Multi-db support test failed for $viewName. Query string: $q", ex)
      }
    }
    // test children save to extra db
    def currentAccountsCount = Query("|querease2:account{count(*)}").unique[Int]
    currentAccountsCount shouldBe 0
    val pa = new PersonAccounts2
    pa.id = 1100
    pa.accounts = List(
      new PersonAccounts2Accounts,
      new PersonAccounts2Accounts,
    )
    qe.save(pa)
    currentAccountsCount shouldBe 2
    pa.accounts = List(
      new PersonAccounts2Accounts,
    )
    qe.save(pa)
    currentAccountsCount shouldBe 1
    // test save / delete to extra db
    val p2 = new Person2
    p2.full_name = "Test Only"
    val newId = qe.save(p2)
    val p2New = qe.get[Person2](newId).get
    qe.delete(p2New)
    qe.get[Person2](newId).isEmpty shouldBe true

    //test list with macro
    qe.list[Person2](Map[String, Any](), orderBy = "id").head.notes shouldBe("no_args")
    Query("{ no_args_macro() x }").map(_.x).toList.head shouldBe("no_args")
  }

  if (isDbAvailable) it should s"crud by keys in $dbName" in {
    val org = new OrganizationKeyTest
    var org_saved: OrganizationKeyTest = null
    val org_main_account = new OrganizationKeyTestMainAccount

    org.name = "org"
    org_main_account.number = "A1"
    org_main_account.balance = 100
    org.main_account = org_main_account
    qe.save(org, forceInsert = true)

    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.name shouldBe "org"
    org_saved.main_account.number shouldBe "A1"
    org_saved.main_account.balance shouldBe 100
    org_main_account.balance = 200
    qe.save(org)

    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.name shouldBe "org"
    org_saved.main_account.number shouldBe "A1"
    org_saved.main_account.balance shouldBe 200

    val org_jk = qe.get[OrganizationJoinsKeyTestCode]("org").get
    org_jk.name shouldBe "org"
    qe.get[OrganizationJoinsKeyTestId](org_jk.id).get.name shouldBe "org"

    // no-field-key test
    var org_nfk = qe.get[OrganizationNoFieldKeyTest1]("org").get
    val macc_id = org_nfk.main_account_id
    (macc_id != null) shouldBe true
    org_nfk.main_account_id = null
    qe.save(org_nfk, params = Map("name" -> "org"))
    org_nfk = null
    org_nfk = qe.get[OrganizationNoFieldKeyTest1]("org").get
    org_nfk.main_account_id shouldBe null
    org_nfk.main_account_id = macc_id
    qe.save(org_nfk, params = Map("name" -> "org"))
    org_nfk = null
    org_nfk = qe.get[OrganizationNoFieldKeyTest1]("org").get
    org_nfk.main_account_id shouldBe macc_id
    org_nfk.toMap shouldBe Map("main_account_id" -> macc_id)

    val a2 = new OrganizationKeyTestAccounts
    a2.number = "A2"
    a2.balance = 2
    val a3 = new OrganizationKeyTestAccounts
    a3.number = "A3"
    a3.balance = 3

    org.accounts = List(a2)
    qe.save(org)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.accounts.map(_.toMap) shouldBe org.accounts.map(_.toMap)

    org.accounts = List(a2, a3)
    qe.save(org)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.accounts.map(_.toMap) shouldBe org.accounts.map(_.toMap)

    a2.balance = 222
    qe.save(org)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.accounts.map(_.toMap) shouldBe org.accounts.map(_.toMap)
    org_saved.accounts(0).balance shouldBe 222

    org.accounts = List(a2)
    qe.save(org)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.accounts.map(_.toMap) shouldBe org.accounts.map(_.toMap)

    val a1k = qe.get[OrganizationAccountKeyTest]("A1").get
    a1k.organization_id = Query("organization[name = 'org'] {id}").unique[Long]
    qe.save(a1k)

    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.accounts.map(_.toMap) shouldBe List(org_main_account, a2).map(_.toMap)

    val org_roc = qe.get[OrganizationReadonlyChildrenTest]("org").get
    org_roc.accounts = List(a2)
    qe.save(org_roc)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.accounts.map(_.toMap) shouldBe List(org_main_account, a2).map(_.toMap)

    val org_rfo = qe.get[OrganizationRefOnlyUpdateTest]("org").get
    org_rfo.main_account.number   shouldBe org_main_account.number
    org_rfo.main_account.balance  shouldBe org_main_account.balance

    org_rfo.main_account.number   = a2.number
    org_rfo.main_account.balance  = a2.balance - 100
    qe.save(org_rfo)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance

    // key insert test
    org_rfo.name   = "other_org"
    qe.insert(qe.viewDef("organization_ref_only_update_test"), org_rfo.toMap)
    org_saved = qe.get[OrganizationKeyTest]("other_org").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance

    // key update test
    org_rfo.name   = "org_name_updated"
    qe.update(qe.viewDef("organization_ref_only_update_test"),
      org_rfo.toMap ++ Map(qe.oldKeyParamName -> Map("name" -> "org")))
    org_saved = qe.get[OrganizationKeyTest]("org_name_updated").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance
    org_rfo.name   = "org"
    qe.update(qe.viewDef("organization_ref_only_update_test"),
      org_rfo.toMap ++ Map(qe.oldKeyParamName -> Map("name" -> "org_name_updated")))
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance

    // upsert test
    org_rfo.name   = "org_ups"
    val org_count_before_ups = Query("organization {count(*)}").unique[Int]
    val org_ups_id = qe.upsert(qe.viewDef("organization_ref_only_update_test"), org_rfo.toMap)._2
    org_ups_id should be > 0L
    val org_count_after_ups  = Query("organization {count(*)}").unique[Int]
    org_count_after_ups shouldBe org_count_before_ups + 1
    org_saved = qe.get[OrganizationKeyTest](org_ups_id).get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance
    org_saved = qe.get[OrganizationKeyTest]("org_ups").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance
    qe.upsert(qe.viewDef("organization_ref_only_update_test"), org_rfo.toMap)
    val org_count_after_ups2 = Query("organization {count(*)}").unique[Int]
    org_count_after_ups2 shouldBe org_count_after_ups
    org_saved = qe.get[OrganizationKeyTest]("org_ups").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance
    org_rfo.main_account = null
    qe.upsert(qe.viewDef("organization_ref_only_update_test"), org_rfo.toMap)
    org_saved = qe.get[OrganizationKeyTest]("org_ups").get
    org_saved.main_account shouldBe null

    org_rfo.name   = "org"
    org_rfo.main_account = null
    qe.save(org_rfo)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account shouldBe null

    org_rfo.main_account = new OrganizationRefOnlyUpdateTestMainAccount
    org_rfo.main_account.number   = org_main_account.number
    org_rfo.main_account.balance  = org_main_account.balance
    qe.save(org_rfo)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account.number   shouldBe org_main_account.number
    org_saved.main_account.balance  shouldBe org_main_account.balance

    val org_rfl = qe.get[OrganizationRefOnlyUpdateLegacyTest]("org").get
    org_rfl.main_account.number   shouldBe org_main_account.number
    org_rfl.main_account.balance  shouldBe org_main_account.balance

    org_rfl.main_account.number   = a2.number
    org_rfl.main_account.balance  = a2.balance - 100
    qe.save(org_rfl)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account.number   shouldBe a2.number
    org_saved.main_account.balance  shouldBe a2.balance

    org_rfl.main_account = null
    qe.save(org_rfl)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account shouldBe null

    org_rfl.main_account = new OrganizationRefOnlyUpdateLegacyTestMainAccount
    org_rfl.main_account.number   = org_main_account.number
    org_rfl.main_account.balance  = org_main_account.balance
    qe.save(org_rfl)
    org_saved = qe.get[OrganizationKeyTest]("org").get
    org_saved.main_account.number   shouldBe org_main_account.number
    org_saved.main_account.balance  shouldBe org_main_account.balance

    val main_account_id = Query("organization[name = 'org'] {main_account_id}").unique[Long]
    qe.get[OrganizationAccountKeyTest2]("A1").get.balance             shouldBe org_main_account.balance
    qe.get[OrganizationAccountKeyTest2](main_account_id).get.balance  shouldBe org_main_account.balance
    val oacc4 = qe.get[OrganizationAccountKeyTest3]("A1").get
    oacc4.organization.name   shouldBe "org"
    oacc4.number = "A4"
    oacc4.organization.name = "org-4"
    qe.insert(qe.viewDef("organization_account_key_test_3"), oacc4.toMap)
    qe.get[OrganizationAccountKeyTest3]("A4").get.organization.name   shouldBe "org-4"
    qe.get[OrganizationAccountKeyTest3]("A1").get.organization.name   shouldBe "org"
  }

  if (isDbAvailable) it should s"query primitive seq-s $dbName" in {
    def getAsMap(viewName: String, id: Int): Map[String, Any] = {
      val view = qe.viewDef(viewName)
      val (q, p) = qe.queryStringAndParams(view, Map.empty, extraFilter = s"id = $id")
      val result = Query(q, p)
      qe.toCompatibleSeqOfMaps(result, view).head
    }
    val pcm1 = getAsMap("person_and_car_11", 1127)
    pcm1("id")      shouldBe 1127
    pcm1("car_ids") shouldBe List(42)
    pcm1("cars")    shouldBe List("X")

    val pco1 = qe.get[PersonAndCar11](1127).get
    pco1.id         shouldBe 1127
    pco1.car_ids    shouldBe List(42)
    pco1.cars       shouldBe List("X")

    val pcm2 = getAsMap("person_and_car_12", 1127)
    pcm2("id")      shouldBe 1127
    pcm1("car_ids") shouldBe List(42)
    pcm2("cars")    shouldBe List("Prius", "Tesla")

    val pco2 = qe.get[PersonAndCar12](1127).get
    pco2.id         shouldBe 1127
    pco1.car_ids    shouldBe List(42)
    pco2.cars       shouldBe List("Prius", "Tesla")
  }

  if (isDbAvailable) it should s"expand from and collapse to primitive types $dbName" in {
    def buildQueryAndGetResult(viewName: String, id: Long) = {
      val view = qe.viewDef(viewName)
      val (q, p) = qe.queryStringAndParams(view, Map("id" -> id))
      val result = Query(q, p)
      result
    }
    def buildQueryAndGetAsMap(viewName: String, id: Long) = {
      val view = qe.viewDef(viewName)
      val result = buildQueryAndGetResult(viewName, id)
      qe.toCompatibleSeqOfMaps(result, view).head
    }
    def getAsMap(queryString: String, viewName: String) =
      qe.toCompatibleSeqOfMaps(Query(queryString, Map.empty), qe.viewDef(viewName)).head

    // expand to map
    getAsMap("""{'name' name, '{"number": 42}' main_account}""", "organization_key_test") shouldBe Map(
      "name" -> "name", "main_account" -> Map("number" -> "42", "balance" -> null), "accounts" -> List())

    // expand to map and wrap
    getAsMap("""{'name' name, '{"number": 42}' accounts}""", "organization_key_test") shouldBe Map(
      "name" -> "name", "main_account" -> null, "accounts" -> List(Map("number" -> "42", "balance" -> null)))

    // expand to array of maps
    getAsMap("""{'name' name, '[{"number": 42}, {"number": 44}]' accounts}""", "organization_key_test") shouldBe Map(
      "name" -> "name", "main_account" -> null, "accounts" -> List(Map("number" -> "42", "balance" -> null), Map("number" -> "44", "balance" -> null)))

    // expand to array of maps and unwrap
    getAsMap("""{'name' name, '[{"number": 42}]' main_account}""", "organization_key_test") shouldBe Map(
      "name" -> "name", "main_account" -> Map("number" -> "42", "balance" -> null), "accounts" -> List())

    // expand to array of primitives
    getAsMap("""{'name' name, '[42, 44]' car_ids}""", "person_and_car_12") shouldBe Map(
      "id" -> null, "name" -> "name", "cars" -> List(), "car_ids" -> List(42, 44))

    // expand to array of primitives and unwrap
    getAsMap("""{'[33]' id, 'name' name}""", "person_and_car_12") shouldBe Map(
      "id" -> 33, "name" -> "name", "cars" -> List(), "car_ids" -> List())

    val org = new OrganizationWithAccountsAndKey
    org.name = "name"
    val id = qe.save(org)

    // build query and expand to map
    buildQueryAndGetAsMap("organization_child_expand_test", id) shouldBe Map(
      "id" -> id, "name" -> "name", "accounts" -> List(Map("id" -> 69, "number" -> "42", "balance" -> null)))

    val o1 = new OrganizationWithAccounts
    o1.fill(buildQueryAndGetResult("organization_child_expand_test", id).head)
    o1.id   shouldBe id
    o1.name shouldBe "name"
    o1.accounts.size shouldBe 1
    o1.accounts(0).id     shouldBe  69
    o1.accounts(0).number shouldBe "42"
    o1.accounts(0).balance shouldBe null

    val o2 = qe.get[OrganizationChildExpandTest](id).get
    o2.id   shouldBe id
    o2.name shouldBe "name"
    o2.accounts.size shouldBe 1
    o2.accounts(0).id     shouldBe  69
    o2.accounts(0).number shouldBe "42"
    o2.accounts(0).balance shouldBe null

    val o3 = new OrganizationWithAccounts
    o3.fill(buildQueryAndGetAsMap("organization_child_expand_test", id))
    o3.id   shouldBe id
    o3.name shouldBe "name"
    o3.accounts.size shouldBe 1
    o3.accounts(0).id     shouldBe  69
    o3.accounts(0).number shouldBe "42"
    o3.accounts(0).balance shouldBe null

    qe.toSaveableMap(o2.toMap, qe.viewDef("organization_child_collapse_test")) shouldBe Map(
      "id" -> id, "name" -> "name", "accounts" -> """[{"id":69,"number":"42","balance":null}]""")
  }

  if (isDbAvailable) it should s"support array types for $dbName" in {
    def getAsMap(viewName: String, id: Long): Map[String, Any] = {
      val view = qe.viewDef(viewName)
      val (q, p) = qe.queryStringAndParams(view, Map.empty, extraFilter = s"id = $id")
      val result = Query(q, p)
      qe.toCompatibleSeqOfMaps(result, view).head
    }

    val a1 = new ArrayTypesTest
    val id = qe.save(a1)
    a1.id  = id

    def compare_o(a1: ArrayTypesTest, a2: ArrayTypesTest) = {
      a2.id shouldBe id
      a2.long_arr       shouldBe a1.long_arr
      a2.string_arr     shouldBe a1.string_arr
      a2.date_arr       shouldBe a1.date_arr
      a2.time_arr       shouldBe a1.time_arr
      a2.date_time_arr  shouldBe a1.date_time_arr
      a2.timetz_arr     shouldBe a1.timetz_arr
      a2.timestamptz_arr shouldBe a1.timestamptz_arr
      a2.int_arr        shouldBe a1.int_arr
      a2.short_arr      shouldBe a1.short_arr
      a2.bigint_arr     shouldBe a1.bigint_arr
      a2.double_arr     shouldBe a1.double_arr
      a2.decimal_arr    shouldBe a1.decimal_arr
      a2.boolean_arr    shouldBe a1.boolean_arr
    }

    def compare_m(a1: ArrayTypesTest, m2: Map[String, Any]) = {
      m2("id")            shouldBe id
      m2("long_arr")      shouldBe a1.long_arr
      m2("string_arr")    shouldBe a1.string_arr
      m2("date_arr")      shouldBe a1.date_arr
      m2("time_arr")      shouldBe a1.time_arr
      m2("date_time_arr") shouldBe a1.date_time_arr
      m2("timetz_arr")    shouldBe a1.timetz_arr
      m2("timestamptz_arr") shouldBe a1.timestamptz_arr
      m2("int_arr")       shouldBe a1.int_arr
      m2("short_arr")     shouldBe a1.short_arr
      m2("bigint_arr")    shouldBe a1.bigint_arr
      m2("double_arr")    shouldBe a1.double_arr
      m2("decimal_arr")   shouldBe a1.decimal_arr
      m2("boolean_arr")   shouldBe a1.boolean_arr
    }

    compare_o(a1, qe.get[ArrayTypesTest](id).get)
    compare_m(a1, getAsMap("array_types_test", id))

    a1.long_arr       = null
    a1.string_arr     = null
    a1.date_arr       = null
    a1.time_arr       = null
    a1.date_time_arr  = null
    a1.timetz_arr     = null
    a1.timestamptz_arr= null
    a1.int_arr        = null
    a1.short_arr      = null
    a1.bigint_arr     = null
    a1.double_arr     = null
    a1.decimal_arr    = null
    a1.boolean_arr    = null
    qe.save(a1)
    compare_o(a1, qe.get[ArrayTypesTest](id).get)
    compare_m(a1, getAsMap("array_types_test", id))

    a1.long_arr       = Nil
    a1.string_arr     = Nil
    a1.date_arr       = Nil
    a1.time_arr       = Nil
    a1.date_time_arr  = Nil
    a1.timetz_arr     = Nil
    a1.timestamptz_arr= Nil
    a1.int_arr        = Nil
    a1.short_arr      = Nil
    a1.bigint_arr     = Nil
    a1.double_arr     = Nil
    a1.decimal_arr    = Nil
    a1.boolean_arr    = Nil
    qe.save(a1)
    compare_o(a1, qe.get[ArrayTypesTest](id).get)
    compare_m(a1, getAsMap("array_types_test", id))

    a1.long_arr       = List(null)
    a1.string_arr     = List(null)
    a1.date_arr       = List(null)
    a1.time_arr       = List(null)
    a1.date_time_arr  = List(null)
    a1.timetz_arr     = List(null)
    a1.timestamptz_arr= List(null)
    a1.int_arr        = List(null)
    a1.short_arr      = List(null)
    a1.bigint_arr     = List(null)
    a1.double_arr     = List(null)
    a1.decimal_arr    = List(null)
    a1.boolean_arr    = List(null)
    qe.save(a1)
    compare_o(a1, qe.get[ArrayTypesTest](id).get)
    compare_m(a1, getAsMap("array_types_test", id))

    a1.long_arr = List(Long.MinValue, 0, 42, Long.MaxValue)
    a1.string_arr = List("one", "two", "three")
    a1.date_arr    = List(
      LocalDate.parse("2021-11-08"),
      LocalDate.parse("2024-04-16"),
    )
    a1.time_arr = List(
      LocalTime.parse("10:42:15"),
      LocalTime.parse("17:06:45"),
    )
    a1.date_time_arr = List(
      LocalDateTime.parse("2021-12-26 23:57:14.0".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME),
      LocalDateTime.parse("2024-01-16 13:09:10.2".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME),
    )
    a1.timetz_arr = List(
      OffsetTime.parse("10:42:15+02:00"),
      OffsetTime.parse("23:59:59.123Z"),
    )
    a1.timestamptz_arr = List(
      OffsetDateTime.parse("2021-12-26T23:57:14+02:00"),
      OffsetDateTime.parse("2024-01-16T13:09:10.200-05:00"),
    )
    a1.int_arr      = List(Int.MinValue, 0, 42, Int.MaxValue)
    a1.short_arr    = List(Short.MinValue, 0.toShort, 42.toShort, Short.MaxValue)
    a1.bigint_arr   = List(BigInt(0), BigInt(Long.MaxValue) + 1)
    a1.double_arr   = List(0, Double.MaxValue)
    a1.decimal_arr  = List(0, BigDecimal(Long.MaxValue, 2))
    a1.boolean_arr  = List(true, false)
    qe.save(a1)

    if (dbName == "hsqldb") // FIXME fix BigDecimal array for hsqldb!   
      a1.decimal_arr = a1.decimal_arr.map(_.round(new java.math.MathContext(17)).setScale(2))
    if (dbName == "hsqldb") { // FIXME hsqldb timestamp arrays drop fractional seconds
      a1.date_time_arr = a1.date_time_arr.map(_.withNano(0))
      a1.timestamptz_arr = a1.timestamptz_arr.map(t => if (t == null) t else t.withNano(0))
    }
    a1.timetz_arr      = timetzArrFromDb(a1.timetz_arr)
    a1.timestamptz_arr = timestamptzArrFromDb(a1.timestamptz_arr)

    compare_o(a1, qe.get[ArrayTypesTest](id).get)
    compare_m(a1, getAsMap("array_types_test", id))

    a1.id = id
    qe.delete(a1)
  }

  if (isDbAvailable) it should s"save and get any json to/from $dbName" in {
    def getAsMap(viewName: String, id: Long): Map[String, Any] = {
      val view = qe.viewDef(viewName)
      val (q, p) = qe.queryStringAndParams(view, Map.empty, extraFilter = s"id = $id")
      val result = Query(q, p)
      qe.toCompatibleSeqOfMaps(result, view).head
    }

    val j1 = new JsonTestAny
    val id = qe.save(j1)
    j1.id  = id

    val jsons = Seq(
      null,
      s"""0""",
      s""""0"""",
      s"""{}""",
      s"""[]""",
      s"""null""",
      s"""{"db": "$dbName"}""",
      s"""["db", "$dbName"]""",
      s"""{"a": [1, "a", {}, [], [42]], "x": 1, "y": 2, "z": "3", "db": "$dbName"}""",
      s"""[{"id": 42, "string": "s_42"}]""",
    )
    for (value <- jsons) yield {
      j1.value = value
      qe.save(j1)
      val j2 = qe.get[JsonTestAny](id).get
      j2.id             shouldBe    id
      j2.value          shouldBe j1.value
    }

    qe.toSaveableMap(Map("id" -> 0, "value" -> Nil), qe.viewDef("json_test_any")) shouldBe Map("id" -> 0, "value" -> "[]")

    var jta: JsonTestArray  = null
    jta = qe.get[JsonTestArray](id).get
    jta.id                  shouldBe j1.id
    jta.children.size       shouldBe     1
    jta.children(0).id      shouldBe    42
    jta.children(0).string  shouldBe "s_42"

    j1.value = """[{"id": 42, "string": "s_42"}, {"id": 69, "string": "s_69"}]"""
    qe.save(j1)
    intercept[RuntimeException] {
      qe.get[JsonTestTypes](j1.id)
    }.getMessage shouldBe "Expected at most one row or element, got more - can not unwrap"

    jta = qe.get[JsonTestArray](id).get
    jta.id                  shouldBe j1.id
    jta.children.size       shouldBe     2
    jta.children(0).id      shouldBe    42
    jta.children(0).string  shouldBe "s_42"
    jta.children(1).id      shouldBe    69
    jta.children(1).string  shouldBe "s_69"

    jta.children(1).string  = "s_69_upd"
    qe.toSaveableMap(jta.toMap, qe.viewDef("json_test_array")) shouldBe Map(
      "id" -> id, "children" -> """[{"id":42,"string":"s_42"},{"id":69,"string":"s_69_upd"}]""")
    qe.save(jta)
    jta = qe.get[JsonTestArray](id).get
    jta.children.size       shouldBe     2
    jta.children(1).string  shouldBe "s_69_upd"

    var jtr: JsonTestArrayResolve  = null
    jtr = qe.get[JsonTestArrayResolve](id).get
    jtr.id                  shouldBe j1.id
    jtr.children.size       shouldBe     0

    jtr.children = jta.children.map { c =>
      new dto.JsonTestArrayResolveChildren().fill(c.toMap)
    }
    jtr.children(1).string = "s_69_upd_2"
    qe.save(jtr)

    jta = qe.get[JsonTestArray](id).get
    jta.id                  shouldBe j1.id
    jta.children.size       shouldBe     2
    jta.children(0).id      shouldBe    42
    jta.children(0).string  shouldBe "s_42"
    jta.children(1).id      shouldBe    69
    jta.children(1).string  shouldBe "s_69_upd_2"

    val bytesR = "Rūķīši".getBytes("UTF-8")
    def normalizeBytes(bytes: Array[Byte]) = if (bytes.sameElements(bytesR)) bytesR else bytes
    val typesTestView = qe.viewDef("json_test_types")
    def toCompatibleMapFromDb(obj: JsonTestTypes, viewName: String = "json_test_types"): Map[String, Any] = {
      val id = qe.save(obj)
      val view = qe.viewDef(viewName)
      val (q, p) = qe.queryStringAndParams(view, Map("id" -> id))
      val result = Query(q, p)
      qe.toCompatibleSeqOfMaps(result, typesTestView).head
    }
    def dtoDbRoundtrip(obj: JsonTestTypes): JsonTestTypes = {
      val id = qe.save(obj)
      qe.get[JsonTestTypes](id).get
    }
    // empty
    val obj = new JsonTestTypes
    obj.id  = id
    dtoDbRoundtrip(obj).toMap  shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap
    val child = new JsonTestTypesChild
    obj.child = child

    // strings
    child.string = "Rūķīši-X-123"
    dtoDbRoundtrip(obj).toMap  shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    // dates and times
    child.date = LocalDate.parse("2021-12-21")
    child.time = LocalTime.parse("10:42:15")
    child.date_time =
      LocalDateTime.parse("2021-12-26 23:57:14.0".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME)
    child.sql_date         = java.sql.Date.valueOf("2022-12-21")
    child.sql_time         = java.sql.Time.valueOf("10:42:17")
    child.sql_date_time    = java.sql.Timestamp.valueOf("2022-12-26 23:57:14.0")
    child.instant          = java.time.Instant.parse("2024-09-30T22:09:24.300Z")
    child.timetz           = OffsetTime.parse("10:42:15+02:00")
    child.timestamptz      = OffsetDateTime.parse("2021-12-26T23:57:14.123+02:00")
    child.offset_date_time = java.time.OffsetDateTime.parse("2024-10-01T01:10:31.222+03:00")
    child.zoned_date_time  = java.time.ZonedDateTime.parse("2024-10-01T01:11:40.443+03:00[Europe/Riga]")
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap
    child.date = null
    child.time = null
    child.date_time = null
    child.timetz        = null
    child.timestamptz   = null
    child.sql_date      = null
    child.sql_time      = null
    child.sql_date_time = null
    child.instant          = null
    child.offset_date_time = null
    child.zoned_date_time  = null

    // negatives
    child.long = Long.MinValue
    child.int = Integer.MIN_VALUE
    child.short = Short.MinValue
    child.bigint = BigInt(Long.MinValue) - 1
    child.double = Double.MinValue
    // child.decimal = BigDecimal(Long.MinValue, 2) // FIXME handle json io decimal   
    child.boolean = false
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    // positives
    child.long = Long.MaxValue
    child.int = Integer.MAX_VALUE
    child.short = Short.MaxValue
    child.bigint = BigInt(Long.MaxValue) + 1
    child.double = Double.MaxValue
    // child.decimal = BigDecimal(Long.MaxValue, 2) // FIXME handle json io decimal   
    child.boolean = true
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    // zeroes
    child.long   = 0L
    child.int    = 0
    child.short  = 0.toShort
    child.bigint = BigInt(0)
    child.double = 0
    child.decimal = BigDecimal(0, 2)
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    // bytes
    // child.bytes = bytesR // TODO handle json io bytes   
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    for (value <- jsons) yield {
      child.json = value
      qe.save(j1)
      dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
      toCompatibleMapFromDb(obj) shouldBe obj.toMap
    }

    // child view
    child.child = new TypesTestChild
    child.child.name = "CHILD-1"
    child.child.date = LocalDate.parse("2021-11-08")  // java.sql.Date.valueOf("2021-11-08")
    child.child.date_time =                           // java.sql.Timestamp.valueOf("2021-12-26 23:57:14.0")
      LocalDateTime.parse("2021-12-26 23:57:14.0".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME)
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    // children
    child.children = List(new TypesTestChild, new TypesTestChild)
    child.children(0).name = "CHILD-2"
    child.children(1).name = "CHILD-3"
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    child.long_arr = List(Long.MinValue, 0, 42, Long.MaxValue)
    child.string_arr = List("one", "two", "three")
    child.date_arr    = List(
      LocalDate.parse("2021-11-08"),
      LocalDate.parse("2024-04-16"),
    )
    child.time_arr = List(
      LocalTime.parse("10:42:15"),
      LocalTime.parse("17:06:45"),
    )
    child.date_time_arr = List(
      LocalDateTime.parse("2021-12-26 23:57:14.1".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME),
      LocalDateTime.parse("2024-01-16 13:09:10.2".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME),
    )
    child.timetz_arr = List(
      OffsetTime.parse("10:42:15+02:00"),
      OffsetTime.parse("23:59:59.123Z"),
    )
    child.timestamptz_arr = List(
      OffsetDateTime.parse("2021-12-26T23:57:14.100+02:00"),
      OffsetDateTime.parse("2024-01-16T13:09:10.200-05:00"),
    )
    child.int_arr      = List(Int.MinValue, 0, 42, Int.MaxValue)
    child.short_arr    = List(Short.MinValue, 0.toShort, 42.toShort, Short.MaxValue)
    child.bigint_arr   = List(BigInt(0), BigInt(Long.MaxValue) + 1)
    child.double_arr   = List(0, Double.MaxValue)
    // child.decimal_arr  = List(0, BigDecimal(Long.MaxValue, 2)) // FIXME handle json io decimal   
    child.boolean_arr  = List(true, false)
    dtoDbRoundtrip(obj).toMap shouldBe obj.toMap

    val c2 = qe.get[JsonTestTypes](id).get.child
    c2.long           shouldBe child.long
    c2.string         shouldBe child.string
    c2.date           shouldBe child.date
    c2.time           shouldBe child.time
    c2.date_time      shouldBe child.date_time
    c2.timetz         shouldBe child.timetz
    c2.timestamptz    shouldBe child.timestamptz
    c2.int            shouldBe child.int
    c2.short          shouldBe child.short
    c2.bigint         shouldBe child.bigint
    c2.double         shouldBe child.double
    c2.decimal        shouldBe child.decimal
    c2.boolean        shouldBe child.boolean
    c2.bytes          shouldBe child.bytes
    c2.json           shouldBe child.json
    c2.long_arr       shouldBe child.long_arr
    c2.string_arr     shouldBe child.string_arr
    c2.date_arr       shouldBe child.date_arr
    c2.time_arr       shouldBe child.time_arr
    c2.date_time_arr  shouldBe child.date_time_arr
    c2.timetz_arr     shouldBe child.timetz_arr
    c2.timestamptz_arr shouldBe child.timestamptz_arr
    c2.int_arr        shouldBe child.int_arr
    c2.bigint_arr     shouldBe child.bigint_arr
    c2.double_arr     shouldBe child.double_arr
    c2.decimal_arr    shouldBe child.decimal_arr
    c2.boolean_arr    shouldBe child.boolean_arr

    val m2 =            getAsMap("json_test_types",  id)("child").asInstanceOf[Map[String @unchecked, _]]
    m2("long_arr")      shouldBe child.long_arr
    m2("string_arr")    shouldBe child.string_arr
    m2("date_arr")      shouldBe child.date_arr
    m2("time_arr")      shouldBe child.time_arr
    m2("date_time_arr") shouldBe child.date_time_arr
    m2("timetz_arr")    shouldBe child.timetz_arr
    m2("timestamptz_arr") shouldBe child.timestamptz_arr
    m2("int_arr")       shouldBe child.int_arr
    m2("short_arr")     shouldBe child.short_arr
    m2("bigint_arr")    shouldBe child.bigint_arr
    m2("double_arr")    shouldBe child.double_arr
    m2("decimal_arr")   shouldBe child.decimal_arr
    m2("boolean_arr")   shouldBe child.boolean_arr

    j1.id = id
    qe.delete(j1)
  }

  if (isDbAvailable) it should s"get list and save view stored in a json column in $dbName" in {
    val c1 = new ColumnTest
    c1.whatever = "w1"
    c1.nested_thing = "n1"
    val id = qe.save(c1)
    c1.id = id

    val g1 = qe.get[ColumnTest](id).get
    g1.id shouldBe id
    g1.whatever shouldBe "w1"
    g1.nested_thing shouldBe "n1"

    g1.whatever = "w2"
    g1.nested_thing = "n2"
    qe.save(g1)
    val g2 = qe.get[ColumnTest](id).get
    g2.whatever shouldBe "w2"
    g2.nested_thing shouldBe "n2"

    val listed = qe.list[ColumnTest](Map.empty[String, Any])
    listed.exists(r => r.id == id && r.whatever == "w2" && r.nested_thing == "n2") shouldBe true

    val p1 = new NestedColumnParent
    p1.payload = new NestedColumnPayload
    p1.payload.a = "aa"
    p1.payload.b = "bb"
    p1.extra = new NestedColumnExtra
    p1.extra.c = "cc"
    val pid = qe.save(p1)
    val p2 = qe.get[NestedColumnParent](pid).get
    p2.id shouldBe pid
    p2.payload.a shouldBe "aa"
    p2.payload.b shouldBe "bb"
    p2.extra.c shouldBe "cc"

    val m1 = new ColumnAndNested
    m1.whatever = "wx"
    m1.extra = new NestedColumnExtra
    m1.extra.c = "cy"
    val mid = qe.save(m1)
    val m2 = qe.get[ColumnAndNested](mid).get
    m2.id shouldBe mid
    m2.whatever shouldBe "wx"
    m2.extra.c shouldBe "cy"

    qe.delete(g2)
    qe.delete(p2)
    qe.delete(m2)
  }

  if (isDbAvailable) it should s"support references to parent fields $dbName" in {
    qe.get[PersonParentRefTest1](1103).get.children(0).mother_full_name shouldBe("Marija Ozola")
  }

  if (isDbAvailable) it should s"support ambiguous ref resolvers $dbName" in {
    val m = new Mother
    var m_saved: Mother = null

    m.name = "Mommy"
    m.id = qe.save(m)

    m_saved = qe.get[Mother](m.id).get
    m_saved.name shouldBe "Mommy"
    m_saved.sex shouldBe "F"
    m_saved.daughters shouldBe Nil

    val d1 = new MotherDaughters()
    d1.name = "D1"
    val d2 = new MotherDaughters()
    d2.name = "D2"
    m.daughters = List(d1, d2)
    qe.save(m)
    m_saved = qe.get[Mother](m.id).get
    m_saved.daughters.length shouldBe 2
    m_saved.daughters(0).name shouldBe d1.name
    m_saved.daughters(0).sex  shouldBe "F"
    m_saved.daughters(1).name shouldBe d2.name
    m_saved.daughters(1).sex  shouldBe "F"

    val child = new PersonFatherSave
    child.name = "child-of-sponsor"
    child.sex  = "F"
    child.sponsor = new PersonFatherSaveSponsor
    child.sponsor.name = "sponsor"
    child.sponsor.sex  = "M"
    val childId = qe.save(child)

    var c_saved: PersonFatherSave = null
    c_saved = qe.get[PersonFatherSave](childId).orNull
    c_saved.name shouldBe "child-of-sponsor"
    c_saved.sponsor.name shouldBe "sponsor"

    val pChild = qe.get[Person](childId).get
    val pSponsor = qe.get[Person](pChild.father_id).get
    pChild.father_id = null
    qe.save(pChild)

    c_saved = qe.get[PersonFatherSave](childId).orNull
    c_saved.name shouldBe "child-of-sponsor"
    c_saved.sponsor shouldBe null

    qe.save(c_saved)
    c_saved = qe.get[PersonFatherSave](childId).orNull
    c_saved.name shouldBe "child-of-sponsor"
    c_saved.sponsor shouldBe null

    qe.delete(pChild)
    c_saved = qe.get[PersonFatherSave](childId).orNull
    c_saved shouldBe null

    qe.delete(pSponsor)
    qe.get[Person](pSponsor.id).orNull shouldBe null
  }

  if (isDbAvailable) it should s"convert result to compatible map for view from $dbName" in {
    val bytesR = "Rūķīši".getBytes("UTF-8")
    def normalizeBytes(bytes: Array[Byte]) = if (bytes.sameElements(bytesR)) bytesR else bytes
    def comparable(map: Map[String, Any]): Map[String, Any] = // scalatest does not compare bytes - normalize
      map.updated("bytes",     Option(map("bytes")).map(_.asInstanceOf[Array[Byte]]).map(normalizeBytes).orNull)
    val typesTestView = qe.viewDef("types_test")
    def toCompatibleMapFromDb(obj: TypesTest, viewName: String = "types_test"): Map[String, Any] = {
      val id = qe.save(obj)
      val view = qe.viewDef(viewName)
      val (q, p) = qe.queryStringAndParams(view, Map("id" -> id))
      val result = Query(q, p)
      qe.toCompatibleSeqOfMaps(result, typesTestView).head
    }
    // empty
    val obj = new TypesTest
    obj.id  = qe.save(obj)
    toCompatibleMapFromDb(obj) shouldBe obj.toMap
    toCompatibleMapFromDb(obj, "types_test_small")      shouldBe obj.toMap
    toCompatibleMapFromDb(obj, "types_test_small_fake") shouldBe obj.toMap

    // strings and dates
    obj.string = "Rūķīši-X-123"
    obj.date = LocalDate.parse("2021-12-21") // java.sql.Date.valueOf("2021-12-21")
    obj.time = LocalTime.parse("10:42:15")   // java.sql.Time.valueOf("10:42:15")
    obj.date_time =                          // java.sql.Timestamp.valueOf("2021-12-26 23:57:14.0")
      LocalDateTime.parse("2021-12-26 23:57:14.0".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME)
    obj.timetz      = OffsetTime.parse("10:42:15.123+02:00")
    obj.timestamptz = OffsetDateTime.parse("2021-12-26T23:57:14.123+02:00")
    val typesMap    = toCompatibleMapFromDb(obj)
    obj.timetz      = timetzFromDb(obj.timetz)
    obj.timestamptz = timestamptzFromDb(obj.timestamptz)
    typesMap shouldBe obj.toMap

    // negatives
    obj.long = Long.MinValue
    obj.int = Integer.MIN_VALUE
    obj.short = Short.MinValue
    obj.bigint = BigInt(Long.MinValue) - 1
    obj.double = Double.MinValue
    obj.decimal = BigDecimal(Long.MinValue, 2)
    obj.boolean = false
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    // positives
    obj.long = Long.MaxValue
    obj.int = Integer.MAX_VALUE
    obj.short = Short.MaxValue
    obj.bigint = BigInt(Long.MaxValue) + 1
    obj.double = Double.MaxValue
    obj.decimal = BigDecimal(Long.MaxValue, 2)
    obj.boolean = true
    toCompatibleMapFromDb(obj) shouldBe obj.toMap

    obj.bytes = bytesR
    comparable(toCompatibleMapFromDb(obj)) shouldBe comparable(obj.toMap)

    // child view
    obj.child = new TypesTestChild
    obj.child.name = "CHILD-1"
    obj.child.date = LocalDate.parse("2021-11-08")  // java.sql.Date.valueOf("2021-11-08")
    obj.child.date_time =                           // java.sql.Timestamp.valueOf("2021-12-26 23:57:14.0")
      LocalDateTime.parse("2021-12-26 23:57:14.0".replace(' ', 'T'), DateTimeFormatter.ISO_LOCAL_DATE_TIME)
    comparable(toCompatibleMapFromDb(obj)) shouldBe comparable(obj.toMap)

    // children
    obj.children = List(new TypesTestChild, new TypesTestChild)
    obj.children(0).name = "CHILD-2"
    obj.children(1).name = "CHILD-3"
    comparable(toCompatibleMapFromDb(obj)) shouldBe comparable(obj.toMap)
  }

  if (isDbAvailable) it should s"support distinct using $dbName" in {
    qe.countAll[Person](Map[String, Any]())         shouldBe 53

    qe.list[DistinctFalse](Map[String, Any]()).size shouldBe 53
    qe.countAll[DistinctFalse](Map[String, Any]())  shouldBe 53

    qe.list[DistinctTrue](Map[String, Any]()).size  shouldBe 25
    qe.countAll[DistinctTrue](Map[String, Any]())   shouldBe 25

    qe.list[DistinctEmpty](Map[String, Any]()).size shouldBe 25
    qe.countAll[DistinctEmpty](Map[String, Any]())  shouldBe 25
  }

  if (isDbAvailable && dbName == "postgresql") it should s"support distinct on (...) using $dbName" in {
    qe.list[DistinctSurname](Map[String, Any]()).size       shouldBe 25
    qe.countAll[DistinctSurname](Map[String, Any]())        shouldBe 25

    qe.list[DistinctMother](Map[String, Any]()).size        shouldBe 17
    qe.countAll[DistinctMother](Map[String, Any]())         shouldBe 17

    qe.list[DistinctMotherFather](Map[String, Any]()).size  shouldBe 20
    qe.countAll[DistinctMotherFather](Map[String, Any]())   shouldBe 20

    qe.list[DistinctSurnameFather](Map[String, Any]()).size shouldBe 40
    qe.countAll[DistinctSurnameFather](Map[String, Any]())  shouldBe 40
  }

  if (isDbAvailable) it should s"support ro lookup plus rw ref in $dbName" in {
    var nc_test = new RoChildRefClashTest
    val p = new Person
    p.name = "nct_name"
    p.sex  = "M"
    val p_id = qe.save(p)
    nc_test.person_id = p_id
    val id = qe.save(nc_test)
    nc_test = qe.get[RoChildRefClashTest](id).get
    nc_test.person.name shouldBe "nct_name"
    nc_test.person.name =        "nct_name_altered"
    qe.save(nc_test)
    nc_test = qe.get[RoChildRefClashTest](id).get
    nc_test.person.name shouldBe "nct_name"
  }

  if (isDbAvailable) it should s"create new instances using $dbName" in {
    qe.create[Person](Map.empty).toMap shouldBe (new Person).toMap
    Option(qe.create(qe.viewDef("person"), Map.empty)).map { row =>
      val p = new Person
      p.fill(row)
      row.close
      p
    }.get.toMap shouldBe (new Person).toMap
    val p2 = new Person2
    p2.full_name = "Name Surname"
    qe.create[Person2](Map.empty).toMap shouldBe p2.toMap
    Option(qe.create(qe.viewDef("person_2"), Map.empty)).map { row =>
      val p = new Person2
      p.fill(row)
      row.close
      p
    }.get.toMap shouldBe p2.toMap
    val p3 = new Person2Ch
    p3.full_name = "Name Surname"
    qe.create[Person2Ch](Map.empty).toMap shouldBe p3.toMap
    Option(qe.create(qe.viewDef("person_2_ch"), Map.empty)).map { row =>
      val p = new Person2Ch
      p.fill(row)
      row.close
      p
    }.get.toMap shouldBe p3.toMap
  }

  if (isDbAvailable) it should s"support optional fields when using $dbName" in {
    val v  = qe.viewDef("organization_account_optional_fields_test")
    val noOptionalFields: FieldFilter = new FieldFilter {
      override def shouldInclude(field: String) = false
      override def childFilter(field: String) = this
    }

    var oa          = new dto.OrganizationAccountOptionalFieldsTest
    oa.number       = Some("123")
    oa.balance      = Some(124)
    val org         = new dto.OrganizationAccountOptionalFieldsTestOrganization
    org.name        = "org-opt"

    oa.toMap        shouldBe Map("id" -> null, "number" -> "123", "balance" -> 124)
    val id          = qe.save(oa)

    oa              = qe.get[dto.OrganizationAccountOptionalFieldsTest](id).get
    oa.id           shouldBe id
    oa.number       shouldBe Some("123")
    oa.balance      shouldBe Some(124)
    oa.organization shouldBe Some(null)
    oa.toMap        shouldBe Map("id" -> id, "number" -> "123", "balance" -> 124, "organization" -> null)
    (new dto.OrganizationAccountOptionalFieldsTest).fill(oa.toMap).toMap shouldBe oa.toMap
    oa.organization = None
    oa.toMap        shouldBe Map("id" -> id, "number" -> "123", "balance" -> 124)
    (new dto.OrganizationAccountOptionalFieldsTest).fill(oa.toMap).toMap shouldBe oa.toMap

    oa.number       = None
    oa.balance      = None
    oa.organization = Some(org)
    oa.toMap        shouldBe Map("id" -> id, "organization" -> Map("name" -> "org-opt"))
    (new dto.OrganizationAccountOptionalFieldsTest).fill(oa.toMap).toMap shouldBe oa.toMap
    qe.save(oa)
    oa              = qe.get[dto.OrganizationAccountOptionalFieldsTest](id).get
    oa.number       shouldBe Some("123")
    oa.balance      shouldBe Some(124)
    oa.organization.get.toMap shouldBe Map("name" -> "org-opt")
    qe.get[dto.OrganizationAccountOptionalFieldsTest](id, noOptionalFields).get.toMap shouldBe Map("id" -> id)
    qe.list[dto.OrganizationAccountOptionalFieldsTest](Map[String, Any](), fieldFilter = noOptionalFields)
      .find(_.id == id).get.toMap shouldBe Map("id" -> id)

    oa.number       = Some("234")
    oa.balance      = Some(235)
    oa.organization = None
    qe.save(oa)
    oa              = qe.get[dto.OrganizationAccountOptionalFieldsTest](id).get
    oa.number       shouldBe Some("234")
    oa.balance      shouldBe Some(235)
    oa.organization.get.toMap shouldBe Map("name" -> "org-opt")

    oa.organization = Some(null)
    qe.save(oa)
    oa              = qe.get[dto.OrganizationAccountOptionalFieldsTest](id).get
    oa.number       shouldBe Some("234")
    oa.balance      shouldBe Some(235)
    oa.organization shouldBe Some(null)

    oa.organization = Some(org)
    qe.save(oa)
    oa.organization.get.toMap shouldBe Map("name" -> "org-opt")

    var oo          = new dto.OrganizationOptionalFieldsTest
    oo.name         = "org-opt"
    oo.toMap        shouldBe Map("name" -> "org-opt")

    val oId         = Query("organization[name = :name] {id}", Map("name" -> "org-opt")).unique[Long]
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe Map("name" -> "org-opt", "accounts" -> List(Map("number" -> "234", "balance" -> 235.00)))
    (new dto.OrganizationOptionalFieldsTest).fill(oo.toMap).toMap shouldBe oo.toMap

    val a1          = new dto.OrganizationOptionalFieldsTestAccounts
    a1.number       = "333"
    a1.balance      = 444

    val a2          = new dto.OrganizationOptionalFieldsTestAccounts
    a2.number       = "555"
    a2.balance      = 747

    oo.accounts     = Some(List(a1))
    qe.save(oo)
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe Map("name" -> "org-opt", "accounts" -> List(Map("number" -> "333", "balance" -> 444)))

    oo.accounts     = None
    qe.save(oo)
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe Map("name" -> "org-opt", "accounts" -> List(Map("number" -> "333", "balance" -> 444)))

    oo.accounts     = Some(List(a2))
    qe.save(oo)
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe Map("name" -> "org-opt", "accounts" -> List(Map("number" -> "555", "balance" -> 747)))

    oo.accounts     = Some(List(a1, a2))
    qe.save(oo)
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe
      Map("name" -> "org-opt", "accounts" -> List(
        Map("number" -> "333", "balance" -> 444),
        Map("number" -> "555", "balance" -> 747),
      ))
    (new dto.OrganizationOptionalFieldsTest).fill(oo.toMap).toMap shouldBe oo.toMap
    qe.get[dto.OrganizationOptionalFieldsTest](oId, noOptionalFields).get.toMap shouldBe Map("name" -> "org-opt")
    qe.list[dto.OrganizationOptionalFieldsTest](Map[String, Any](), fieldFilter = noOptionalFields)
      .find(_.name == "org-opt").map(_.toMap).get shouldBe Map("name" -> "org-opt")

    oo.accounts     = Some(null)
    qe.save(oo)
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe Map("name" -> "org-opt", "accounts" -> List())
    (new dto.OrganizationOptionalFieldsTest).fill(oo.toMap).toMap shouldBe oo.toMap

    oo.accounts     = Some(Nil)
    qe.save(oo)
    oo              = qe.get[dto.OrganizationOptionalFieldsTest](oId).get
    oo.toMap        shouldBe Map("name" -> "org-opt", "accounts" -> List())
    (new dto.OrganizationOptionalFieldsTest).fill(oo.toMap).toMap shouldBe oo.toMap
  }

  if (isDbAvailable) it should s"return id on insert and save to $dbName" in {
    qe.insert(qe.viewDef("noid_test"),   Map("id"    -> 42, "nm"    -> "dadada")) shouldBe 42
    qe.save  (qe.viewDef("noid_test"),   Map("id"    -> 42, "nm"    -> "dadadu"), null, Update, null, null) shouldBe 42
    qe.insert(qe.viewDef("noid_test_2"), Map("no_id" -> 44, "no_nm" -> "dadada")) shouldBe 44
    qe.save  (qe.viewDef("noid_test_2"), Map("no_id" -> 44, "no_nm" -> "dadadu"), null, Update, null, null) shouldBe 44
  }
}

object QuereaseDbTests {
  val conf = ConfigFactory.load()
  val MainDb:  String   = null // "querease"
  val ExtraDb: String   = "querease2"
  val dataPath = "test/data"
  class ThreadLocalDateFormat(val pattern: String) extends ThreadLocal[SimpleDateFormat] {
    override def initialValue = { val f = new SimpleDateFormat(pattern); f.setLenient(false); f }
    def apply(date: Date) = get.format(date)
    def format(date: Date) = get.format(date)
  }
  val Timestamp = new ThreadLocalDateFormat("yyyy.MM.dd HH:mm:ss.SSS")

  def loadJdbcDrivers: Unit = {
    // Load drivers sequentially to avoid deadlocks
    Class.forName("org.hsqldb.jdbc.JDBCDriver")
    Class.forName("org.postgresql.Driver")
  }

  val TresqlLogger: Logging#TresqlLogger = { (msg, _, topic) =>
    val topicName = topic match {
      case LogTopic.info   => "info  "
      case LogTopic.ort    => null
      case LogTopic.params => "params"
      case LogTopic.sql    => "sql --"
      case LogTopic.tresql => "tresql"
      case LogTopic.sql_with_params => null
    }
    if (topicName != null && conf.getBoolean("debug"))
      println(Timestamp(new Date()) + s"  [$topicName]  $msg")
  }

  val Env  = new ThreadLocalResources { override def logger = TresqlLogger }
  val Env2 = new ThreadLocalResources { override def logger = TresqlLogger }
  def getEnv(db: String) = db match {
    case MainDb  => Env
    case ExtraDb => Env2
  }
  def setEnv(db: String, dialect: CoreTypes.Dialect, conn: Connection) = {
    Env.extraResources = Map("" -> Env, ExtraDb -> Env2)
    val env = getEnv(db)
    conn.setAutoCommit(false)
    env.dialect = dialect
    env.metadata = db match {
      case MainDb   => TresqlMetadata(qe.tableMetadata.tableDefs, qe.typeDefs, qe.macrosClass,
        null, qe.aliasToDb, qe.nameToViewDef)
      case ExtraDb  => TresqlMetadata(qe.tableMetadata.tableDefs, qe.typeDefs, qe.macrosClass,
        null, qe.aliasToDb, qe.nameToViewDef).extraDbToMetadata(ExtraDb)
    }
    env.idExpr = s => "nextval('seq')"
    env.setMacros(new QuereaseTestMacros)
    env.conn = conn
  }
  def clearEnv = {
    if (Env.conn != null) Env.conn.close
    if (Env2.conn != null) Env2.conn.close
    Env.conn = null
    Env2.conn = null
  }
  def executeStatements(db: String, statements: String*): Unit = {
    val conn = getEnv(db).conn
    val statement = conn.createStatement
    try statements foreach { s =>
      try {
        statement.execute(s)
      } catch {
        case util.control.NonFatal(ex) =>
          throw new RuntimeException(s"Failed to execute sql statement:\n$s", ex)
      }
    }
    finally statement.close()
  }
  def commit = {
    executeStatements(MainDb,  "commit")
    executeStatements(ExtraDb, "commit")
  }

  def loadSampleData: Unit = {
    loadPersonData
    loadCarData
    loadCurrencyData
    loadGuidelineData
  }

  implicit val resources: org.tresql.Resources = Env
  def loadPersonData: Unit = {
    def person(id: Long, name: String, surname: String, mId: Option[Long], fId: Option[Long]) = {
      def toId(id: Long) = java.lang.Long.valueOf(id + 1000)
      val p = new Person
      p.id = toId(id)
      p.name = name
      p.surname = surname
      p.sex = if (name endsWith "s") "M" else "F"
      p.mother_id = mId.map(toId).orNull
      p.father_id = fId.map(toId).orNull
      p
    }
    val personsString = fileToString(dataPath + "/" + "persons-in.txt")
    def savePerson(p: Person) = {
      val p2 = new Person2
      p2.id = p.id
      p2.full_name = List(p.name, p.surname).mkString(" ")
      qe.save(p,  forceInsert = true)
      qe.save(p2, forceInsert = true)
    }
    personsString split "\\n" foreach (_.trim.split("\\s+").toList match {
      case id :: name :: surname :: Nil =>
        savePerson(person(id.toLong, name, surname, None, None))
      case id :: name :: surname :: mId :: Nil =>
        savePerson(person(id.toLong, name, surname, Some(mId.toLong), None))
      case id :: name :: surname :: mId :: fId :: Nil =>
        savePerson(person(id.toLong, name, surname, Some(mId.toLong), Some(fId.toLong)))
      case Nil =>
      case x => sys.error("unexpected format: " + x)
    })
  }

  def loadCarData: Unit = {
    // sample data
    Query("+car_schema.person_car {id, person_id, car_name} [1, 1127, 'Prius']")
    Query("+car_schema.person_car {id, person_id, car_name} [2, 1127, 'Tesla']")
  }

  def loadGuidelineData: Unit = {
    // sample data
    Query("+guideline.guideline {id, description, category} [1, 'd1', 'diagnosis']")
    Query("+guideline.guideline {id, description, category} [2, 'd2', 'treatment']")
    Query("+guideline.criteria {id, guideline_id, decimal_value} [11, 1, 111]")
    Query("+guideline.criteria {id, guideline_id, decimal_value} [12, 1, 121]")
    Query("+guideline.criteria {id, guideline_id, decimal_value} [21, 2, 212]")
  }

  def loadCurrencyData: Unit = {
    // sample data
    val currency = new Currency
    currency.code = "EUR"
    currency.name = "Euro"
    qe.save(currency, forceInsert = true)
  }
}
