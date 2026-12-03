package test

import java.io.PrintWriter
import java.time.{LocalDate, LocalDateTime, LocalTime, OffsetDateTime, OffsetTime}
import java.util.Base64
import org.scalatest.flatspec.{AnyFlatSpec => FlatSpec}
import org.scalatest.matchers.should.Matchers
import dto._
import org.mojoz.metadata.{TableMetadata, Type, ViewDef}
import org.mojoz.metadata.in.YamlMd
import org.mojoz.metadata.in.YamlTableDefLoader
import org.mojoz.querease._
import org.tresql.{OrtMetadata, RowLike}

import scala.collection.immutable.{Map, Seq}
import scala.io.Source

class QuereaseTests extends FlatSpec with Matchers {
  import QuereaseTests._
  /* TODO convert or copy save-to maps tests to persistence metadata tests
  "objects" should "produce correct save-to maps" in {
    def asKeys(instance: Dto) =
      qio.asInstanceOf[ScalaDtoQuereaseIo[Dto]].toSaveableMap(instance).toList.sortBy(_._1).map {
        case (k, v) if k endsWith "->" => k + v
        case (k, v) => k
      }
    def keys(instance: Dto) =
      asKeys(instance).mkString("; ")
    def resolverKeys(instance: Dto) =
      asKeys(instance).filter(_.indexOf("->") >= 0).toList.sorted.mkString("; ")

    keys(new ResolverTestAccount1) should be(List(
      "code",
      "code->bank_id=checked_resolve(_, array(bank[code = _]{id}@(2))," +
          " 'Failed to identify value of \"code\" (from resolver_test_account_1) - ' || coalesce(_::text, 'null'))",
      "id"
    ).mkString("; "))
    keys(new ResolverTestAccount2) should be(List(
      "code",
      "code->bank_id=checked_resolve(coalesce(:code::text, :some_other_variable::text), array(bank[code = :code && :some_other_variable]{id}@(2))," +
          " 'Failed to identify value of \"code\" (from resolver_test_account_2) - ' || concat_ws(', ', coalesce(:code::text, 'null'), coalesce(:some_other_variable::text, 'null')))",
      "id"
    ).mkString("; "))
    keys(new ResolverTestAccountSelfRef1) should be(List(
      "name",
      "name->id=checked_resolve(_, array(account;account/bank?[bank.code || ', ' || bank.name || ', ' || account.id = _]{account.id}@(2))," +
          " 'Failed to identify value of \"name\" (from resolver_test_account_self_ref_1) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestBank1) should be("name->name='My bank'")
    resolverKeys(new ResolverTestBank2) should be("name->name=_ || ' saved'")
    keys(new ResolverTestAccountCurrency1) should be(List(
      "account",
      "account->account_id=checked_resolve(_, array(account[billing_account = _]{id}@(2))," +
          " 'Failed to identify value of \"account\" (from resolver_test_account_currency_1) - ' || coalesce(_::text, 'null'))",
      "currency_name",
      "currency_name->currency_code=checked_resolve(_, array(currency[name = _]{code}@(2))," +
          " 'Failed to identify value of \"currency_name\" (from resolver_test_account_currency_1) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson1) should be(List(
      "father->father_id=checked_resolve(_, array(person[name || surname = _]{id}@(2))," +
          " 'Failed to identify value of \"father\" (from resolver_test_person_1) - ' || coalesce(_::text, 'null'))",
      "mother->mother_id=checked_resolve(_, array(person[name || surname = _]{id}@(2))," +
          " 'Failed to identify value of \"mother\" (from resolver_test_person_1) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson2) should be(List(
      "father->father_id=checked_resolve(_, array(person[name || ' ' || surname || ' (#1)' = _]{person.id}@(2))," +
          " 'Failed to identify value of \"father\" (from resolver_test_person_2) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson3) should be(List(
      "father->father_id=checked_resolve(_, array(person[name || ' ' || surname || ' (#4)' = _]{id}@(2))," +
          " 'Failed to identify value of \"father\" (from resolver_test_person_3) - ' || coalesce(_::text, 'null'))",
      "mother->mother_id=checked_resolve(_, array(person[name || ' ' || surname || ' (#2)' = _]{person.id}@(2))," +
          " 'Failed to identify value of \"mother\" (from resolver_test_person_3) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson4) should be(List(
      "father->father_id=2",
      "mother->mother_id=1"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson5) should be(List(
      "father->father_id=checked_resolve(_, array(person[name || ' ' || surname || ' (#7)' = _]{id}@(2))," +
          " 'Failed to identify value of \"father\" (from resolver_test_person_5) - ' || coalesce(_::text, 'null'))",
      "mother->mother_id=checked_resolve(_, array(person[name || ' ' || surname || ' (#5)' = _]{person.id}@(2))," +
          " 'Failed to identify value of \"mother\" (from resolver_test_person_5) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson6) should be(List(
      "father->father_id=4",
      "mother->mother_id=3"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson7) should be(List(
      "mother->mother_id=checked_resolve(_, array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = _]{person.id}@(2))," +
          " 'Failed to identify value of \"mother\" (from resolver_test_person_7) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new ResolverTestPerson8) should be(List(
      "mother->mother_id=checked_resolve(_, array(person p1;p1[p1.father_id]person father?[p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' = _]{p1.id}@(2))," +
          " 'Failed to identify value of \"mother\" (from resolver_test_person_8) - ' || coalesce(_::text, 'null'))"
    ).mkString("; "))
    resolverKeys(new NestedResolverTest1) should be(List(
      "mother->mother_id=checked_resolve(coalesce(:mother::text, :other_field::text), array(person;person[person.father_id]person father?[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother &" +
        " person.father_id = checked_resolve(:other_field::text, array(" +
          "person p1;p1[p1.father_id]person father?[:other_field = p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)']{p1.id}@(2))," +
          " 'Failed to identify value of \"other_field\" (from person_multitable_choice_resolver_implied_1) - ' || coalesce(:other_field::text, 'null'))]{person.id}@(2))," +
          " 'Failed to identify value of \"mother\" (from nested_resolver_test_1) - ' || concat_ws(', ', coalesce(:mother::text, 'null'), coalesce(:other_field::text, 'null')))"
    ).mkString("; "))
  }
  */

  "querease" should "build correct persistence metadata" in {
    import org.tresql.OrtMetadata._
    // TODO use json or some other strings for persistence metadata?
    qe.persistenceMetadata("json_test_array") shouldBe View(
      List(SaveTo("json_io_test", Set(), List())),
      Some(Filters(None, None, None)),
      null,
      List(Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
        Property("value", TresqlValue(":children::json"), false, true, true)
      ),
      null
    )
    qe.persistenceMetadata("json_test_array_resolve") shouldBe View(
      List(SaveTo("json_io_test", Set(), List())),
      Some(Filters(None, None, None)),
      null,
      List(Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
        Property("value", TresqlValue(":children::json"), false, true, true)
      ),
      null
    )
    qe.persistenceMetadata("organization_with_accounts") shouldBe View(
      List(SaveTo("organization",Set(),List())),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("main_account_id",TresqlValue(
          """(checked_resolve(:main_account, array(organization_account[number = :main_account]{id}@(2)), """ +
          """'Failed to identify value of "main_account" (from organization_with_accounts) - ' || coalesce(:main_account::text, 'null')))""",
          ),false,true,true),
        Property("accounts",ViewValue(
          View(
            List(SaveTo("organization_account",Set(),List())),
            Some(Filters(None,None,None)),
            null,
            List(
              Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
              Property("number",TresqlValue(":number"),false,true,true),
              Property("balance",TresqlValue(":balance"),false,true,true)
            ),
            null
          ),
          SaveOptions(true,false,true),
        ), false, true, true)
      ),
      null
    )
    qe.persistenceMetadata("organization_with_accounts_and_key") shouldBe View(
      List(SaveTo("organization",Set(),List("id"))),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("main_account_id",TresqlValue(
          """(checked_resolve(:main_account, array(organization_account[number = :main_account]{id}@(2)), """ +
          """'Failed to identify value of "main_account" (from organization_with_accounts_and_key) - ' || coalesce(:main_account::text, 'null')))""",
          ),false,true,true),
        Property("accounts",ViewValue(
          View(
            List(SaveTo("organization_account",Set(),List())),
            Some(Filters(None,None,None)),
            null,
            List(
              Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
              Property("number",TresqlValue(":number"),false,true,true),
              Property("balance",TresqlValue(":balance"),false,true,true)
            ),
            null
          ),
          SaveOptions(true,false,true),
        ), false, true, true)
      ),
      null
    )
    qe.persistenceMetadata("save_to_multi_test_01") shouldBe View(
      List(
        SaveTo("person",Set(),List()),
        SaveTo("sys_user",Set("person_id", "id"),List()),
      ),
      Some(Filters(None,None,None)),
      "u",
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("sex",TresqlValue("('M')"),false,true,true),
        Property("password",TresqlValue(":password"),false,true,true),
      ),
      null
    )
    qe.persistenceMetadata("resolver_test_person_7") shouldBe View(
      List(SaveTo("person",Set(),List())),
      Some(Filters(None,None,None)),
      "p7",
      List(
        Property("mother_id",TresqlValue(
          """(checked_resolve(:mother, array(person;person[person.father_id]person father?""" +
            """[person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' = :mother]""" +
            """{person.id}@(2)), 'Failed to identify value of "mother" (from resolver_test_person_7) - ' ||""" +
            """ coalesce(:mother::text, 'null')))""",
        ), false, true, true
      )),
      null
    )

    qe.persistenceMetadata("organization_key_test") shouldBe View(
      List(SaveTo("organization",Set(),List("name"))),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("name",KeyValue("if_defined_or_else(:'old key'.name?, :'old key'.name?, :name)",TresqlValue(":name")),false,true,true),
        Property("main_account_id",LookupViewValue("main_account",View(
          List(SaveTo("organization_account",Set(),List("number"))),
          Some(Filters(None,None,None)),
          null,
          List(
            Property("number",KeyValue("if_defined_or_else(:'old key'.number?, :'old key'.number?, :number)", TresqlValue(":number"), None),false,true,true),
            Property("balance",TresqlValue(":balance"),false,true,true),
          ),
          null,
        )), false, true, true),
        Property("accounts",ViewValue(
          View(
            List(SaveTo("organization_account",Set(),List("number"))),
            Some(Filters(None,None,None)),
            null,
            List(
              Property("number",KeyValue("if_defined_or_else(:'old key'.number?, :'old key'.number?, :number)", TresqlValue(":number"), None),false,true,true),
              Property("balance",TresqlValue(":balance"),false,true,true),
            ),
            null
          ),
          SaveOptions(true,false,true),
        ), false, true, true),
      ),
      null,
    )

    qe.persistenceMetadata("mother") shouldBe View(
      List(SaveTo("person",Set(),List())),
      Some(Filters(None,None,None)),
      "m",
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("sex",TresqlValue("('F')"),false,true,true),
        Property("daughters",ViewValue(
          View(
            List(SaveTo("person",Set("mother_id"),List())),
            Some(Filters(None,None,None)),
            "d",
            List(
              Property("name",TresqlValue(":name"),false,true,true),
              Property("sex",TresqlValue("('F')"),false,true,true),
            ),
            null,
          ),
          SaveOptions(true,false,true),
        ), false, true, true),
      ),
      null,
    )

    qe.persistenceMetadata("person_father_save") shouldBe View(
      List(SaveTo("person", Set(), List())),
      Some(Filters(None, None, None)),
      "p",
      List(
        Property("name", TresqlValue(":name"), false, true, true),
        Property("sex", TresqlValue(":sex"), false, true, true),
        Property("father_id", LookupViewValue("sponsor", View(
          List(SaveTo("person", Set("father_id"), List())),
          Some(Filters(None, None, None)),
          "f",
          List(
            Property("name", TresqlValue(":name"), false, true, true),
            Property("sex", TresqlValue(":sex"), false, true, true)
          ), null
        )), false, true, true)
      ), null
    )

    qe.persistenceMetadata("person_with_parents_1") shouldBe View(
      List(SaveTo("person", Set(), List())),
      Some(Filters(None, None, None)),
      "p",
      List(
        Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
        Property("name", TresqlValue(":name"), false, true, true),
        Property("surname", TresqlValue(":surname"), false, true, true),
        Property("sex", TresqlValue(":sex"), false, true, true),
        Property("mother_id", LookupViewValue("mother", View(
          List(SaveTo("person", Set(), List())),
          Some(Filters(None, None, None)),
          "m",
          List(
            Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
            Property("name", TresqlValue(":name"), false, true, true),
            Property("surname", TresqlValue(":surname"), false, true, true),
            Property("sex", TresqlValue("(coalesce(:sex, 'F'))"), false, true, true)
          ),
          null
        )), false, true, true),
        Property("father_id", LookupViewValue("father", View(
          List(SaveTo("person", Set(), List())),
          Some(Filters(None, None, None)),
          "f",
          List(
            Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
            Property("name", TresqlValue(":name"), false, true, true),
            Property("surname", TresqlValue(":surname"), false, true, true),
            Property("sex", TresqlValue("(coalesce(:sex, 'M'))"), false, true, true)),
          null
        )), false, true, true)
      ),
      null
    )

    qe.persistenceMetadata("organization_with_facts") shouldBe View(
      List(SaveTo("organization", Set(), List()), SaveTo("organization_facts", Set("organization_id", "id"), List())),
      Some(Filters(None, None, None)),
      "o",
      List(
        Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
        Property("name", TresqlValue(":name"), false, true, true),
        Property("actual_address_id", LookupViewValue("actual_address", View(
          List(SaveTo("address", Set(), List())),
          Some(Filters(None, None, None)),
          "a",
          List(
            Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
            Property("name", TresqlValue(":name"), false, true, true)
          ), null
        )), false, true, true),
        Property("legal_address_id", LookupViewValue("legal_address", View(
          List(SaveTo("address", Set(), List())),
          Some(Filters(None, None, None)),
          "a",
          List(
            Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
            Property("name", TresqlValue(":name"), false, true, true)
          ), null
        )), false, true, true)
      ), null
    )

    qe.persistenceMetadata("organization_ref_only_update_test") shouldBe View(
      List(SaveTo("organization",Set(),List("name"))),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("name",KeyValue("if_defined_or_else(:'old key'.name?, :'old key'.name?, :name)",TresqlValue(":name")),false,true,true),
        Property("main_account_id",TresqlValue(
          """(checked_resolve(:main_account.number::text,""" +
            """ array(organization_account[number = :main_account.number] {organization_account.id}),""" +
            """ 'Failed to identify value of "main_account"""" +
            """ (from organization_ref_only_update_test) - ' || coalesce(:main_account.number::text, 'null')))""",
        ), false, true, true),
      ),
      null,
    )
    qe.persistenceMetadata("table_alias_test_bank_1") shouldBe View(
      List(
        SaveTo("bank",Set(),List()),
        SaveTo("country",Set("code"),List()),
      ),
      Some(Filters(None,None,None)),
      "bk",
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("bank.code",TresqlValue(":code"),false,true,true),
        Property("bank.name",TresqlValue(":bk_name"),false,true,true),
        Property("country.name",TresqlValue(":cr_name"),false,true,true),
      ),
      null,
    )

    qe.persistenceMetadata("organization_account_optional_fields_test") shouldBe View(
      List(
        SaveTo("organization_account",Set(),List()),
      ),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("number",TresqlValue(":number?"),true,true,true),
        Property("balance",TresqlValue(":balance?"),true,true,true),
        Property("organization_id",LookupViewValue("organization",View(
          List(
            SaveTo("organization",Set(),List("name")),
          ),
          Some(Filters(None,None,None)),
          null,
          List(
            Property("name", KeyValue("if_defined_or_else(:'old key'.name?, :'old key'.name?, :name)", TresqlValue(":name"), None),false,true,true),
          ),
          null,
        )), true, true, true),
      ),
      null,
    )

    qe.persistenceMetadata("person_recursive_test_1") shouldBe View(
      List(
        SaveTo("person",Set(),List()),
      ),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("surname",TresqlValue(":surname"),false,true,true),
        Property("sex",TresqlValue(":sex"),false,true,true),
        Property("mother_id",LookupViewValue("mother",View(
          List(
            SaveTo("person",Set(),List()),
          ),
          Some(Filters(None,None,None)),
          null,
          List(
            Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
            Property("name",TresqlValue(":name"),false,true,true),
            Property("surname",TresqlValue(":surname"),false,true,true),
            Property("sex",TresqlValue(":sex"),false,true,true),
          ),
          null,
        )), false, true, true)
      ),
      null,
    )

    qe.persistenceMetadata("person_recursive_test_1", Map("mother" -> Map("name" -> "x"))) shouldBe View(
      List(
        SaveTo("person",Set(),List()),
      ),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("surname",TresqlValue(":surname"),false,true,true),
        Property("sex",TresqlValue(":sex"),false,true,true),
        Property("mother_id",LookupViewValue("mother",View(
          List(
            SaveTo("person",Set(),List()),
          ),
          Some(Filters(None,None,None)),
          null,
          List(
            Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
            Property("name",TresqlValue(":name"),false,true,true),
            Property("surname",TresqlValue(":surname"),false,true,true),
            Property("sex",TresqlValue(":sex"),false,true,true),
            Property("mother_id",LookupViewValue("mother",View(
              List(
                SaveTo("person",Set(),List()),
              ),
              Some(Filters(None,None,None)),
              null,
              List(
                Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
                Property("name",TresqlValue(":name"),false,true,true),
                Property("surname",TresqlValue(":surname"),false,true,true),
                Property("sex",TresqlValue(":sex"),false,true,true),
              ),
              null,
            )), false, true, true)
          ),
          null,
        )), false, true, true)
      ),
      null,
    )

    qe.persistenceMetadata("person_recursive_test_2") shouldBe View(
      List(
        SaveTo("person",Set("mother_id"),List("id")),
      ),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("surname",TresqlValue(":surname"),false,true,true),
        Property("sex",TresqlValue(":sex"),false,true,true),
        Property("children",ViewValue(
          View(
            List(
              SaveTo("person",Set("mother_id"),List("id")),
            ),
            Some(Filters(None,None,None)),
            null,
            List(
              Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
              Property("name",TresqlValue(":name"),false,true,true),
              Property("surname",TresqlValue(":surname"),false,true,true),
              Property("sex",TresqlValue(":sex"),false,true,true),
            ),
            null,
          ),
          SaveOptions(true,false,true),
        ), false, true, true)
      ),
      null,
    )

    qe.persistenceMetadata("person_recursive_test_2", Map("children" -> Seq(Map("name" -> "x")))) shouldBe View(
      List(
        SaveTo("person",Set("mother_id"),List("id")),
      ),
      Some(Filters(None,None,None)),
      null,
      List(
        Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
        Property("name",TresqlValue(":name"),false,true,true),
        Property("surname",TresqlValue(":surname"),false,true,true),
        Property("sex",TresqlValue(":sex"),false,true,true),
        Property("children",ViewValue(
          View(
            List(
              SaveTo("person",Set("mother_id"),List("id")),
            ),
            Some(Filters(None,None,None)),
            null,
            List(
              Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
              Property("name",TresqlValue(":name"),false,true,true),
              Property("surname",TresqlValue(":surname"),false,true,true),
              Property("sex",TresqlValue(":sex"),false,true,true),
              Property("children",ViewValue(
                View(
                  List(
                    SaveTo("person",Set("mother_id"),List("id")),
                  ),
                  Some(Filters(None,None,None)),
                  null,
                  List(
                    Property("id",KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))),false,true,false),
                    Property("name",TresqlValue(":name"),false,true,true),
                    Property("surname",TresqlValue(":surname"),false,true,true),
                    Property("sex",TresqlValue(":sex"),false,true,true),
                  ),
                  null,
                ),
                SaveOptions(true,false,true),
              ), false, true, true)
            ),
            null,
          ),
          SaveOptions(true,false,true),
        ), false, true, true)
      ),
      null,
    )

    // TODO test hierarchial recursive save with non-ambiguous child ref
    //      for single (implied lookup) and multiple children
  }

  "querease" should "load key" in {
    import org.mojoz.querease.QuereaseMetadata.AugmentedQuereaseViewDef
    qe.viewNameToKeyFieldNames("fake_key_test"      ) shouldBe Seq("id", "sha_256")
    qe.viewNameToKeyFields("fake_key_test").find(_.fieldName == "id"     ).get.type_.name           shouldBe "long"
    qe.viewNameToKeyFields("fake_key_test").find(_.fieldName == "sha_256").get.type_.name           shouldBe "string"

    qe.viewNameToKeyFieldNames("typed_fake_key_test") shouldBe Seq("id", "sha_256")
    qe.viewNameToKeyFields("typed_fake_key_test").find(_.fieldName == "id"     ).get.type_.name     shouldBe "string"
    qe.viewNameToKeyFields("typed_fake_key_test").find(_.fieldName == "sha_256").get.type_.name     shouldBe "string"

    qe.viewNameToKeyFieldNames("field_like_key_test") shouldBe Seq("id", "choice")
    qe.viewNameToKeyFields("field_like_key_test").find(_.fieldName == "id"     ).get.type_.name     shouldBe "long"
    qe.viewNameToKeyFields("field_like_key_test").find(_.fieldName == "id"     ).get.comments       shouldBe "Identifier"
    qe.viewNameToKeyFields("field_like_key_test").find(_.fieldName == "choice" ).get.enum_          shouldBe Seq("a", "bb", "cc")
    qe.viewNameToKeyFields("field_like_key_test").find(_.fieldName == "choice" ).get.type_.length   shouldBe  Some(2)
    qe.viewNameToKeyFields("field_like_key_test").find(_.fieldName == "choice" ).get.comments       shouldBe "Enum in key"
  }

  "querease" should "parse field order-by" in {
    qe.viewDef("field_order_by_test").field("nm").orderBy shouldBe "name, noid_id"
  }

  "querease" should "build correct query" in {
    qe.queryStringAndParams(qe.viewDef("noid_test"), Map.empty)._1 should be(
      "noid_test {noid_test.noid_id id, noid_test.name nm}#(id)"
    )
  }

  "querease" should "place outer join modifier after alias" in {
    // tresql 14 allows only `table alias?`, not `table? alias`
    val currency = qe.viewDef("currency")
    val view = currency.copy(
      name = "join_mod_after_alias",
      fields = Seq(
        currency.field("code"),
        currency.field("name").copy(
          name = "country_currency_name",
          isExpression = true,
          expression = "country.currency.name",
        ),
      ),
    )
    qe.queryStringAndParams(view, Map.empty)._1 should be(
      "currency; currency/country?; country/currency currency_2? " +
      "{currency.code, currency_2.name country_currency_name}"
    )
  }

  "view compiler" should "compile query according to view column" in {
    qe.allQueryStrings(qe.viewDef("column_test")).map(_.query) shouldBe Seq(
      "json_col_test {json_col_test.id, json_col_test.payload}"
    )
  }

  "view compiler" should "compile query according to child view column" in {
    qe.allQueryStrings(qe.viewDef("nested_column_parent")).map(_.query) shouldBe Seq(
      "json_col_test {json_col_test.id, json_col_test.payload payload, json_col_test.extra extra}"
    )
  }

  "querease" should "build persistence metadata for column-stored view" in {
    import org.tresql.OrtMetadata._
    qe.persistenceMetadata("column_test") shouldBe View(
      List(SaveTo("json_col_test", Set(), List())),
      Some(Filters(None, None, None)),
      null,
      List(
        Property("id", KeyValue("if_defined_or_else(:'old key'.id?, :'old key'.id?, :id)", AutoValue(":id"), Some(AutoValue(":id"))), false, true, false),
        Property("payload", TresqlValue(":payload::json"), false, true, true),
      ),
      null
    )
  }

  "querease" should "pack column-stored fields into json for save" in {
    qe.toSaveableMap(
      Map("id" -> 1L, "whatever" -> "w", "nested_thing" -> "n"),
      qe.viewDef("column_test"),
    ) shouldBe Map("id" -> 1L, "payload" -> """{"id":1,"whatever":"w","nested_thing":"n"}""")
    qe.toSaveableMap(
      Map("id" -> 2L, "whatever" -> "w", "extra" -> Map("c" -> "cc")),
      qe.viewDef("column_and_nested"),
    ) shouldBe Map(
      "id" -> 2L,
      "extra" -> """{"c":"cc"}""",
      "payload" -> """{"id":2,"whatever":"w"}""",
    )
  }

  "querease" should "support custom key fields" in {
    qe.viewNameToKeyFields("account_details").size shouldBe 2
    qe.viewNameToKeyFields("account_details")
      .map(_.fieldName).mkString(", ") shouldBe "bank_id, bank_code"
  }

  "querease" should "produce compatible map for view" in {
    val m1: Map[String, String] = Map(
      "id"        -> "1",
      "long"      -> "2",
      "string"    -> "s",
      "date"      -> "2025-02-24",
      "time"      -> "21:30",
      "date_time" -> "2025-02-24 21:30",
      "timetz"    -> "21:30+04:00",
      "timestamptz" -> "2025-02-24 21:30+04:00",
      "int"       -> "3",
      "short"     -> "7",
      "bigint"    -> "4",
      "double"    -> "5.2",
      "decimal"   -> "6.3",
      "boolean"   -> "true",
      "bytes"     -> "aQ==",
    )
    val expected = qe.viewNameToMapZero("types_test") ++ Map(
      "id"        -> 1L,
      "long"      -> 2L,
      "string"    -> "s",
      "date"      -> LocalDate.parse("2025-02-24"),
      "time"      -> LocalTime.parse("21:30"),
      "date_time" -> LocalDateTime.parse("2025-02-24T21:30"),
      "timetz"    -> OffsetTime.parse("21:30+04:00"),
      "timestamptz" -> OffsetDateTime.parse("2025-02-24T21:30+04:00"),
      "int"       -> Integer.valueOf(3),
      "short"     -> 7.toShort,
      "bigint"    -> BigInt(4),
      "double"    -> 5.2,
      "decimal"   -> BigDecimal(6.3),
      "boolean"   -> true,
      "bytes"     -> Array[Byte](105),
      "child"     -> null,
      "children"  -> Nil,
    )
    val mc: Map[String, Map[String, String]] = Map(
      "child"     -> Map("name" -> "n", "date" -> "2025-02-25", "date_time" -> "2025-02-25 14:00"),
      "children"  -> Map("name" -> "X", "date" -> "2025-03-25", "date_time" -> "2025-03-25 14:05"),
    )
    val ec: Map[String, Any] = Map(
      "child"     -> Map("name" -> "n", "date" -> LocalDate.parse("2025-02-25"), "date_time" -> LocalDateTime.parse("2025-02-25T14:00")),
      "children"  -> List(Map("name" -> "X", "date" -> LocalDate.parse("2025-03-25"), "date_time" -> LocalDateTime.parse("2025-03-25T14:05"))),
    )
    def keyToClassName(kv: (String, Any)): (String, String) = kv match {
      case (k, null) => k -> null
      case (k, v)    => k -> v.getClass.getName
    }
    def bytesToString(kv: (String, Any)): (String, Any) = kv match {
      case (k, b: Array[Byte]) => k -> Base64.getEncoder.encodeToString(b)
      case x            => x
    }
    qe.toCompatibleMap(m1, qe.viewDef("types_test")).map(keyToClassName) shouldBe expected.map(keyToClassName)
    qe.toCompatibleMap(m1, qe.viewDef("types_test")).map(bytesToString)  shouldBe expected.map(bytesToString)

    val m2 = m1 ++ mc
    val expectd2 = expected ++ ec
    qe.toCompatibleMap(m2, qe.viewDef("types_test")).map(bytesToString)  shouldBe expectd2.map(bytesToString)
  }

  "querease" should "select referenced fields correctly" in {
    qe.queryStringAndParams(qe.viewDef("resolver_test_person_2"), Map.empty)._1 should be(
      "person p2 {" +
      "p2.id, " +
      "(person[p2.mother_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) mother, " +
      "(person[id = p2.father_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) father}"
    )
    qe.queryStringAndParams(qe.viewDef("ref_expression_test_person_2b"), Map.empty)._1 should be(
      "person p2 {" +
      "p2.id, " +
      "(person[person.id = p2.mother_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) mother, " +
      "(person[person.id = p2.father_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) father}"
    )
    qe.queryStringAndParams(qe.viewDef("ref_expression_test_person_2c"), Map.empty)._1 should be(
      "person p2 {" +
      "p2.id, " +
      "(person[person.id = p2.mother_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) mother, " +
      "(person[person.id = p2.father_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) father}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_test_person_3"), Map.empty)._1 should be(
      "person p3 {" +
      "p3.id, " +
      "(person[p3.mother_id = id + 3]{person.name || ' ' || person.surname || ' (#2)' full_name}) mother, " +
      "(person[person.id = p3.father_id]{person.name || ' ' || person.surname || ' (#3)' full_name}) father}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_test_person_5"), Map.empty)._1 should be(
      "person p5 {" +
      "p5.id, " +
      "(person[p5.mother_id = id + 5]{person.name || ' ' || person.surname || ' (#5)' full_name}) mother, " +
      "(person[person.id = p5.father_id]{person.name || ' ' || person.surname || ' (#6)' full_name}) father}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_test_person_6"), Map.empty)._1 should be(
      "person p6 {" +
      "p6.id, " +
      "(person[person.id = p6.mother_id]{person.name || ' ' || person.surname || ' (#5)' full_name}) mother, " +
      "(person[person.id = p6.father_id]{person.name || ' ' || person.surname || ' (#6)' full_name}) father}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_test_person_7"), Map.empty)._1 should be(
      "person p7 {" +
      "(person;person[person.father_id]person father?[person.id = p7.mother_id]{person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' full_name}) mother}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_test_person_8"), Map.empty)._1 should be(
      "person p8 {" +
      "(person p1;p1[p1.father_id]person father?[p1.id = p8.mother_id]{p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' full_name}) mother}"
    )
    qe.queryStringAndParams(qe.viewDef("ref_test_bank_2"), Map.empty)._1 should be(
      "bank {" +
      "bank.name, " +
      "(country[country.code = bank.country_code]{country.code || ' - ' || country.name c2_and_name}) country}"
    )
    qe.queryStringAndParams(qe.viewDef("ref_test_bank_3"), Map.empty)._1 should be(
      "bank b3 {" +
      "b3.name, " +
      "(country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) country_c3_and_name}"
    )

    // test alias clash resolvement in implicit resolver joins
    qe.queryStringAndParams(qe.viewDef("resolver_alias_clash_test_person_7_a"), Map.empty)._1 should be(
      "person {" +
      "(person_2 (# mother_id) { null{person.mother_id} } person_2[person.id = person_2.mother_id]person;" +
      "person[person.father_id]person father?{person.name || ' ' || person.surname || ' of ' || father.name || ' (#7)' full_name}) mother}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_alias_clash_test_person_8_a"), Map.empty)._1 should be(
      "person p1 {" +
      "(p1_2 (# mother_id) { null{p1.mother_id} } p1_2[p1.id = p1_2.mother_id]person p1;" +
      "p1[p1.father_id]person father?{p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' full_name}) mother}"
    )
    qe.queryStringAndParams(qe.viewDef("resolver_alias_clash_test_person_8_b"), Map.empty)._1 should be(
      "person father {" +
      "(father_2 (# mother_id) { null{father.mother_id} } father_2[p1.id = father_2.mother_id]person p1;" +
      "p1[p1.father_id]person father?{p1.name || ' ' || p1.surname || ' of ' || father.name || ' (#8)' full_name}) mother}"
    )

    // test implied join to self
    qe.queryStringAndParams(qe.viewDef("self_ref_test_account_1"), Map.empty)._1 should be(
      "account {(account_2 (# id) { null{account.id} } account_2[account.id = account_2.id]account;" +
      "account/bank?{bank.code || ', ' || bank.name || ', ' || account.id name}) full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("self_ref_test_account_2"), Map.empty)._1 should be(
      "account a1 {(account;account/bank?[account.id = a1.id]{bank.code || ', ' || bank.name || ', ' || account.id name}) full_name}"
    )

    // test ambiguity resolver
    qe.queryStringAndParams(qe.viewDef("ambiguity_resolver_test_person_1"), Map.empty)._1 should be(
      "person p1 {" +
      "(person[person.id = p1.id]{person.name || ' ' || person.surname || ' (#1)' full_name}) this_name, " +
      "(person[person.id = p1.father_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) fath_name, " +
      "(person[person.id = p1.mother_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) moth_name, " +
      "(person[person.id = p1.mother_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) mother, " +
      "(person[person.id = p1.mother_id]{person.name || ' ' || person.surname || ' (#1)' full_name}) ma}"
    )

    // test resolver in filter
    qe.queryStringAndParams(qe.viewDef("filter_with_resolver_test_1"), Map("mother" -> "mother"))._1 should be(
      "person" +
      "[mother_id = checked_resolve(if_defined_or_else(:mother?, :mother?::text, null)," +
      " array(person;person[person.mother_id]person mother?[" +
      "if_defined_or_else(:mother?, mother.name || mother.surname = :mother & person.id::text ~ '%6', false)]{person.mother_id}@(2))," +
      " 'Failed to identify value of \"mother\" (from filter_with_resolver_test_1) - ' ||" +
      " if_defined_or_else(:mother?, coalesce(:mother?::text, 'null'), '[missing]'))" +
      "] {person.name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_resolver_test_2"), Map("mother" -> "mother"))._1 should be(
      "person" +
      "[person[mother_id = checked_resolve(if_defined_or_else(:mother?, :mother?::text, null)," +
      " array(person[person.name || ' ' || person.surname || ' (#1)' = :mother?]{person.id}@(2))," +
      " 'Failed to identify value of \"mother\" (from filter_with_resolver_test_2) - ' ||" +
      " if_defined_or_else(:mother?, coalesce(:mother?::text, 'null'), '[missing]'))]{1}" +
      "] {person.name}"
    )

    // test field-ref in filter
    qe.queryStringAndParams(qe.viewDef("ref_test_bank_4"), Map.empty)._1 should be(
      "bank b3[(country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) = :country_c3_and_name?] " +
      "{b3.name, (country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) country_c3_and_name}"
    )
    qe.queryStringAndParams(qe.viewDef("ref_test_bank_5"), Map.empty)._1 should be(
      "bank b3[(country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) = :country_choice_3_c3_and_name?] " +
      "{b3.name, (country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) country_c3_and_name}"
    )
    qe.queryStringAndParams(qe.viewDef("ref_test_bank_6"), Map.empty)._1 should be(
      "bank b3[(country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) = :cc?] " +
      "{b3.name, (country c3[c3.code = b3.country_code]{c3.code3 || ' - ' || c3.name c3_and_name}) country_c3_and_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_1"), Map("full_name" -> "full_name"))._1 should be(
      "person[person.name || ' ' || person.surname = :full_name?] {person.name || ' ' || person.surname full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_2"), Map("full_name" -> "full_name"))._1 should be(
      "person[person.name || ' ' || person.surname = :full_name] {person.name || ' ' || person.surname full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_3"), Map("full_name" -> "full_name"))._1 should be(
      "person[(person_2 (# id) { null{person.id} } person_2[person.id = person_2.id]person{person.name || ' ' || person.surname full_name}) = :full_name] " +
      "{(person_2 (# id) { null{person.id} } person_2[person.id = person_2.id]person{person.name || ' ' || person.surname full_name}) full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_4"), Map("full_name" -> "full_name"))._1 should be(
      "person p1[(person[person.id = p1.id]{person.name || ' ' || person.surname full_name}) = :full_name] " +
      "{(person[person.id = p1.id]{person.name || ' ' || person.surname full_name}) full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_5"), Map("full_name" -> "full_name"))._1 should be(
      "person p1[(person[person.id = p1.id]{person.name || ' ' || person.surname full_name}) = :full_name] " +
      "{(person[person.id = p1.father_id]{person.name || ' ' || person.surname full_name}) father_full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_6"), Map("full_name" -> "full_name"))._1 should be(
      "person p1[(person[person.id = p1.father_id]{person.name || ' ' || person.surname full_name}) = :full_name] " +
      "{(person[person.id = p1.id]{person.name || ' ' || person.surname full_name}) full_name}"
    )
    qe.queryStringAndParams(qe.viewDef("filter_with_field_ref_test_7"), Map("full_name" -> "full_name"))._1 should be(
      "person p1[(person[person.id = p1.id]{person.name || ' ' || person.surname full_name}) = :full_name] " +
      "{(person[person.id = p1.id]{person.name || ' ' || person.surname full_name}) full_name}"
    )
  }
  "implicit querease" should "be found" in {
    val c1 = new dto.PersonName
    c1.name = "Simona"
    val c2 = new dto.PersonName
    c2.name = "Sigita"
    val pi = new dto.PersonInfo
    pi.name = "Gunzi"
    pi.father_name = "Juris"
    pi.sex = "V"
    pi.children = List(c1, c2);
    pi.toString should be(
      "dto.PersonInfo{name: Gunzi, surname: null, sex: V, mother_name: null, father_name: Juris, " +
      "maternal_grandmother: null, maternal_grandfather: null, paternal_grandmother: null, paternal_grandfather: null, " +
      "children: (dto.PersonName{name: Simona}, dto.PersonName{name: Sigita}), father: null}"
    )
    pi.toMap should be(
      Map("name" -> "Gunzi", "surname" -> null, "sex" -> "V", "mother_name" -> null, "father_name" -> "Juris",
          "maternal_grandmother" -> null, "maternal_grandfather" -> null, "paternal_grandmother" -> null, "paternal_grandfather" -> null,
          "children" -> List(Map("name" -> "Simona"), Map("name" -> "Sigita")), "father" -> null))
  }

  "dto generator" should "generate correct dto code" in {
    val generator = new ScalaDtoGenerator(qe) {
      override val useTresqlInterpolator = true
    }
    val dtosPath = "test/dtos"
    val expectedDtos: String = fileToString(dtosPath + "/" + "dtos-out.scala")
    val producedDtos: String = generator.generateScalaSource(Nil, qe.nameToViewDef.values.toList.sortBy(_.name), Nil)
    if (expectedDtos != producedDtos)
      toFile(dtosPath + "/" + "dtos-out-produced.scala", producedDtos)
    expectedDtos shouldBe producedDtos
  }

  "tresql metadata" should "report correct table metadata" in {
    val md = new TresqlMetadata(qe.tableMetadata.tableDefs)
    val mdPath = "test/metadata"
    val mdFilePath: String = mdPath + "/" + "tresql-table-metadata-out.yaml"
    val expectedMd: String = fileToString(mdFilePath)
    val producedMd: String = md.tableMetadataString
    if (expectedMd != producedMd)
      toFile(mdPath + "/" + "tresql-table-metadata-out-produced.yaml", producedMd)
    expectedMd shouldBe producedMd
    // roundtrip test
    val mdFromFile = (new TresqlMetadataFactory).create(Map("tableMetadataFile" -> mdFilePath)).metadata.asInstanceOf[TresqlMetadata]
    val roundtripProducedMd = mdFromFile.tableMetadataString
    if (expectedMd != roundtripProducedMd)
      toFile(mdPath + "/" + "tresql-table-metadata-out-produced-round.yaml", roundtripProducedMd)
    expectedMd shouldBe roundtripProducedMd
  }
}

object Naming {
  def dbName(name: String) = {
    val parts = dasherize(name).split("[\\-\\_]")
    val hadPrefix = name.startsWith("_")
    val hadSuffix = name.endsWith("_")
    val clean = parts.toList
      .map(_.toLowerCase)
      .mkString("_")
      .replace("__", "_")
    (hadPrefix, hadSuffix) match {
      case (true, true) => "_" + clean + "_"
      case (true, false) => "_" + clean
      case (false, true) => clean + "_"
      case (false, false) => clean
    }
  }
  def dasherize(name: String) = {
    val (upper, digit, other) = (1, 2, 3)
    val buf = new StringBuilder(name.length() * 2)
    var charType = 0
    var prevCharType = 0
    for (i <- 0 to (name.length - 1)) {
      val c = name.charAt(i)
      if (Character.isUpperCase(c)) charType = upper
      else if (Character.isDigit(c)) charType = digit
      else charType = other
      if (i > 0
        && charType != prevCharType
        && !(prevCharType == upper && charType == other)) {
        buf.append('-')
      }
      if (charType == upper) buf.append(Character.toLowerCase(c))
      else buf.append(c)
      prevCharType = charType
    }
    buf.toString
  }
}

object QuereaseTests {
  def dbName(name: String) =
    Naming.dbName(name)
      .replace("_1", "1") // no underscore before 1 in our database names
      .replace("_2", "2") // no underscore before 2 in our database names
      .replace("_3", "3") // no underscore before 3 in our database names
      .replace("_4", "4") // no underscore before 4 in our database names
      .replace("_5", "5") // no underscore before 5 in our database names
      .replace("_6", "6") // no underscore before 6 in our database names
      .replace("_7", "7") // no underscore before 7 in our database names
      .replace("_8", "8") // no underscore before 8 in our database names
      .replace("_9", "9") // no underscore before 9 in our database names

   object TestQuerease extends Querease with compiling.ViewCompiler {
     override lazy val tableMetadata =
       new TableMetadata(new YamlTableDefLoader(yamlMetadata, metadataConventions).tableDefs, dbName, aliasToDb)
     override lazy val yamlMetadata =
        YamlMd.fromFiles(path = "test/tables") ++
        YamlMd.fromFiles(path = "test/views")
     override protected lazy val viewNameToFieldOrdering =
       nameToViewDef.map(kv => (kv._1, new FieldOrdering(
         kv._2.fields
          .map(_.fieldName)
          .zipWithIndex.toMap)
       ))
     override def viewNameFromMf[T <: AnyRef](implicit mf: Manifest[T]): String =
       Naming.dasherize(mf.runtimeClass.getSimpleName).replace("-", "_")
     def persistenceMetadata(viewName: String, data: Map[String, Any] = Map.empty): OrtMetadata.View =
       persistenceMetadata(nameToViewDef(viewName), data)
     override protected def resolvableCastToText(typeOpt: Option[Type]) =
       "::text" // always cast - for hsqldb since v2.3.4
   }
  implicit val qe: TestQuerease.type = TestQuerease
  implicit val qio: QuereaseIo[Dto] = new ScalaDtoQuereaseIo[Dto](TestQuerease)
  val nl = System.getProperty("line.separator")
  def fileToString(filename: String) = {
    val source = Source.fromFile(filename)
    val body = source.mkString
    source.close()
    body.replace(nl, "\n") // normalize newlines
  }
  def toFile(filename: String, message: String): Unit = {
    val out = new PrintWriter(filename, "UTF-8")
    try out.print(message) finally out.close
  }
}
