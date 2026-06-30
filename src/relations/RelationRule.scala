package relations

trait RelationRule {
  def name: String

  def extract(context: RuleContext): Seq[ExtractedRelation]

  protected def evidence(rule: String, arcs: DependencyArc*): Seq[String] =
    arcs.map(arc => rule + ":" + arc.head.lemma + "-" + arc.label + "->" + arc.dependent.lemma)

  protected def relation(kind: String,
                         predicate: String,
                         confidence: Double,
                         arguments: Seq[PredicateArgument],
                         evidenceItems: Seq[String]): ExtractedRelation =
    ExtractedRelation(kind, predicate, arguments, confidence, evidenceItems)
}

object DependencyRuleCatalog {
  val englishObservedLabels: Set[String] = Set(
    "case", "nmod", "root", "det", "nsubj", "obj", "flat", "obl", "compound", "amod", "nmod:tmod",
    "iobj", "aux", "acl:relcl", "cop", "conj", "cc", "obl:tmod", "nummod", "mark", "xcomp",
    "advmod", "discourse", "appos", "expl", "parataxis", "list", "det:predet", "dislocated",
    "advcl", "ccomp", "nmod:poss", "acl", "fixed", "compound:prt", "reparandum", "cc:preconj",
    "aux:pass", "dep", "nsubj:outer", "csubj"
  )

  val turkishObservedLabels: Set[String] = Set(
    "punct", "root", "nmod", "nsubj", "obl", "amod", "obj", "advmod", "det", "conj", "compound",
    "nmod:poss", "case", "advcl", "acl", "cc", "ig", "nummod", "flat", "ccomp", "p", "parataxis",
    "nn", "cop", "advmod:emph", "aux", "xcomp", "npadvmod", "dobj", "compound:lvc", "csubj",
    "mark", "prep", "poss", "pobj", "iobj", "rcmod", "appos", "compound:redup", "obl:tmod",
    "dep:der", "prt", "list", "attr", "mwe", "fixed", "tmod", "pcomp", "num", "discourse:q",
    "vocative", "acomp", "aux:q", "cc:preconj", "nmod:part", "narg", "goeswith", "dep", "remnant",
    "orphan", "dislocated", "clf", "predet", "clas", "nsubj:outer", "csubj:cop", "preconj",
    "neg", "number", "obl:agent", "nsubj:cop", "nmod:comp", "reparandum", "csubj:outer"
  )

  val supportedRelationKinds: Seq[String] = Seq(
    "predicate", "is_a", "instance_of", "part_of", "has_a", "located_in", "source", "destination",
    "time", "manner", "purpose", "cause", "agent_of", "attribute_of", "modifier_of", "quantifies",
    "coordination", "lexical_compound", "lexical_fixed", "phrasal_predicate", "name", "apposition",
    "comparison", "topic", "clausal_complement", "adverbial_clause", "relative_clause"
  )
}

class PredicateArgumentRule extends RelationRule {
  override val name = "predicate_arguments"

  private val subjectLabels = Set("nsubj", "csubj")
  private val objectLabels = Set("obj", "dobj", "iobj", "pobj")
  private val obliqueLabels = Set("obl", "npadvmod", "advmod", "prep", "p")
  private val complementLabels = Set("xcomp", "ccomp", "attr", "acomp", "pcomp")
  private val predicatePos = Set("VERB", "AUX")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.sentence.words
      .filter(word => predicatePos.contains(word.pos) || context.children(word, subjectLabels ++ objectLabels ++ complementLabels).nonEmpty)
      .flatMap(predicate => {
        val subjects = context.children(predicate, subjectLabels)
          .map(arc => PredicateArgument("subject", arc.dependent, arc.label))
        val objects = context.children(predicate, objectLabels)
          .map(arc => PredicateArgument(if (context.baseLabel(arc.label) == "iobj") "indirect_object" else "object", arc.dependent, arc.label))
        val obliques = context.children(predicate, obliqueLabels)
          .map(arc => PredicateArgument(context.caseMarker(arc.dependent).map("obl:" + _).getOrElse("oblique"), arc.dependent, arc.label))
        val complements = context.children(predicate, complementLabels)
          .map(arc => PredicateArgument("complement", arc.dependent, arc.label))
        val particles = context.children(predicate, Set("compound:prt", "prt"))
          .map(arc => PredicateArgument("particle", arc.dependent, arc.label))
        val args = subjects ++ objects ++ obliques ++ complements ++ particles

        if (args.nonEmpty) {
          Some(relation("predicate", context.phrase(predicate), 0.9, args,
            context.outgoing.getOrElse(predicate.index, Seq()).filter(arc => args.exists(_.word == arc.dependent)).map(arc => name + ":" + arc.label)))
        }
        else None
      })
  }
}

class CopularIsARule extends RelationRule {
  override val name = "copular_is_a"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => context.baseLabel(arc.label) == "cop").flatMap(copArc => {
      val nominalPredicate = copArc.head
      context.child(nominalPredicate, Set("nsubj", "csubj")).map(subjectArc => {
        relation("is_a", context.phrase(nominalPredicate), 0.95,
          Seq(PredicateArgument("entity", subjectArc.dependent, subjectArc.label),
            PredicateArgument("class", nominalPredicate, "cop")),
          evidence(name, copArc, subjectArc))
      })
    })
  }
}

class AppositiveIsARule extends RelationRule {
  override val name = "appositive_is_a"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("appos", "attr").contains(context.baseLabel(arc.label))).map(arc => {
      relation("is_a", "be", 0.75,
        Seq(PredicateArgument("entity", arc.dependent, arc.label),
          PredicateArgument("class", arc.head, "head")),
        evidence(name, arc))
    })
  }
}

class NameRule extends RelationRule {
  override val name = "name"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("flat", "goeswith", "list").contains(context.baseLabel(arc.label))).map(arc => {
      relation("name", "alias", 0.8,
        Seq(PredicateArgument("head", arc.head, "head"),
          PredicateArgument("name_part", arc.dependent, arc.label)),
        evidence(name, arc))
    })
  }
}

class PartOfRule extends RelationRule {
  override val name = "part_of"

  private val genitiveMarkers = Set("of", "nin", "nın", "nun", "nün", "in", "ın", "un", "ün")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("nmod", "nmod:poss", "nmod:part").contains(arc.label) || context.baseLabel(arc.label) == "nmod").flatMap(arc => {
      val marker = context.caseMarker(arc.dependent)
      val hasGenitiveMarker = marker.exists(genitiveMarkers.contains)
      val hasGenitiveFeature = arc.dependent.features.exists(feature => feature.contains("Case=Gen") || feature.contains("Poss"))

      if (arc.label == "nmod:poss" || arc.label == "nmod:part" || hasGenitiveMarker || hasGenitiveFeature) {
        Some(relation("part_of", "part_of", 0.8,
          Seq(PredicateArgument("part", arc.head, arc.label),
            PredicateArgument("whole", arc.dependent, marker.getOrElse(arc.label))),
          evidence(name, arc)))
      }
      else None
    })
  }
}

class HasARule extends RelationRule {
  override val name = "has_a"

  private val possessionPredicates = Set("have", "has", "sahip", "var", "olmak", "ait")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val verbal = context.sentence.words
      .filter(word => possessionPredicates.contains(word.lemma))
      .flatMap(predicate => {
        for {
          owner <- context.child(predicate, Set("nsubj", "csubj"))
          owned <- context.child(predicate, Set("obj", "dobj", "obl", "pobj", "attr"))
        } yield relation("has_a", context.phrase(predicate), 0.85,
          Seq(PredicateArgument("owner", owner.dependent, owner.label),
            PredicateArgument("owned", owned.dependent, owned.label)),
          evidence(name, owner, owned))
      })

    val possessive = context.arcs.filter(arc => Set("nmod:poss", "poss").contains(arc.label)).map(arc => {
      relation("has_a", "has", 0.75,
        Seq(PredicateArgument("owner", arc.dependent, arc.label),
          PredicateArgument("owned", arc.head, "head")),
        evidence(name, arc))
    })

    verbal ++ possessive
  }
}

class AttributeRule extends RelationRule {
  override val name = "attribute"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val adjectival = context.arcs.filter(arc => Set("amod", "acomp", "attr").contains(context.baseLabel(arc.label))).map(arc => {
      relation("attribute_of", "attribute", 0.8,
        Seq(PredicateArgument("attribute", arc.dependent, arc.label),
          PredicateArgument("entity", arc.head, "head")),
        evidence(name, arc))
    })

    val relative = context.arcs.filter(arc => Set("acl", "acl:relcl", "rcmod").contains(arc.label) || context.baseLabel(arc.label) == "acl").map(arc => {
      relation("relative_clause", arc.dependent.lemma, 0.7,
        Seq(PredicateArgument("head", arc.head, arc.label),
          PredicateArgument("clause", arc.dependent, arc.label)),
        evidence(name, arc))
    })

    adjectival ++ relative
  }
}

class ModifierRule extends RelationRule {
  override val name = "modifier"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("advmod", "advmod:emph", "predet", "det:predet", "det").contains(arc.label) || context.baseLabel(arc.label) == "advmod").map(arc => {
      relation("modifier_of", "modifier", 0.65,
        Seq(PredicateArgument("modifier", arc.dependent, arc.label),
          PredicateArgument("head", arc.head, "head")),
        evidence(name, arc))
    })
  }
}

class LexicalCompoundRule extends RelationRule {
  override val name = "lexical_compound"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val compoundLabels = Set("compound", "compound:lvc", "compound:redup", "compound:prt", "nn", "fixed", "mwe")
    context.arcs.filter(arc => compoundLabels.contains(arc.label) || compoundLabels.contains(context.baseLabel(arc.label))).map(arc => {
      val kind =
        if (arc.label == "compound:prt" || arc.label == "prt") "phrasal_predicate"
        else if (arc.label == "fixed" || arc.label == "mwe") "lexical_fixed"
        else "lexical_compound"

      relation(kind, context.phrase(arc.head), 0.8,
        Seq(PredicateArgument("head", arc.head, "head"),
          PredicateArgument("component", arc.dependent, arc.label)),
        evidence(name, arc))
    })
  }
}

class CoordinationRule extends RelationRule {
  override val name = "coordination"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => context.baseLabel(arc.label) == "conj").map(arc => {
      val connector = context.children(arc.head, Set("cc", "cc:preconj", "preconj")).map(_.dependent.lemma).mkString(" ")
      val predicate = if (connector.nonEmpty) connector else "and"
      relation("coordination", predicate, 0.7,
        Seq(PredicateArgument("left", arc.head, "head"),
          PredicateArgument("right", arc.dependent, arc.label)),
        evidence(name, arc))
    })
  }
}

class TemporalRule extends RelationRule {
  override val name = "time"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val temporalLabels = Set("nmod:tmod", "obl:tmod", "tmod", "npadvmod")
    context.arcs.filter(arc => temporalLabels.contains(arc.label)).map(arc => {
      relation("time", "time", 0.85,
        Seq(PredicateArgument("event", arc.head, "head"),
          PredicateArgument("time", arc.dependent, arc.label)),
        evidence(name, arc))
    })
  }
}

class SpatialRule extends RelationRule {
  override val name = "space"

  private val sourceMarkers = Set("from", "out", "away", "dan", "den")
  private val destinationMarkers = Set("to", "into", "toward", "towards", "a", "e")
  private val locationMarkers = Set("in", "on", "at", "over", "under", "between", "among", "inside", "outside", "with", "de", "da", "ta", "te")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("obl", "prep", "p", "nmod").contains(context.baseLabel(arc.label))).flatMap(arc => {
      val marker = context.caseMarker(arc.dependent)
      val kind =
        if (marker.exists(sourceMarkers.contains) || context.hasFeature(arc.dependent, "Case=Abl")) "source"
        else if (marker.exists(destinationMarkers.contains) || context.hasFeature(arc.dependent, "Case=Dat")) "destination"
        else if (marker.exists(locationMarkers.contains) || context.hasFeature(arc.dependent, "Case=Loc")) "located_in"
        else ""

      if (kind.nonEmpty) {
        Some(relation(kind, marker.getOrElse(kind), 0.8,
          Seq(PredicateArgument("event_or_entity", arc.head, "head"),
            PredicateArgument("location", arc.dependent, arc.label)),
          evidence(name, arc)))
      }
      else None
    })
  }
}

class MannerRule extends RelationRule {
  override val name = "manner"

  private val mannerMarkers = Set("with", "by", "like", "via", "through", "ile", "gibi")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val fromAdvmod = context.arcs.filter(arc => context.baseLabel(arc.label) == "advmod").map(arc => {
      relation("manner", "manner", 0.65,
        Seq(PredicateArgument("event", arc.head, "head"),
          PredicateArgument("manner", arc.dependent, arc.label)),
        evidence(name, arc))
    })

    val fromCase = context.arcs.filter(arc => Set("obl", "prep", "p").contains(context.baseLabel(arc.label))).flatMap(arc => {
      val marker = context.caseMarker(arc.dependent)
      if (marker.exists(mannerMarkers.contains)) {
        Some(relation("manner", marker.getOrElse("manner"), 0.75,
          Seq(PredicateArgument("event", arc.head, "head"),
            PredicateArgument("manner", arc.dependent, arc.label)),
          evidence(name, arc)))
      }
      else None
    })

    fromAdvmod ++ fromCase
  }
}

class PurposeRule extends RelationRule {
  override val name = "purpose"

  private val purposeMarkers = Set("to", "for", "in_order_to", "üzere", "için", "diye")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val marked = context.arcs.filter(arc => Set("advcl", "xcomp", "obl", "prep", "p").contains(context.baseLabel(arc.label))).flatMap(arc => {
      val marker = context.caseMarker(arc.dependent).orElse(context.children(arc.dependent, Set("mark")).headOption.map(_.dependent.lemma))
      if (marker.exists(purposeMarkers.contains)) {
        Some(relation("purpose", marker.getOrElse("purpose"), 0.8,
          Seq(PredicateArgument("event", arc.head, "head"),
            PredicateArgument("goal", arc.dependent, arc.label)),
          evidence(name, arc)))
      }
      else None
    })

    marked
  }
}

class CauseRule extends RelationRule {
  override val name = "cause"

  private val causeMarkers = Set("because", "because_of", "since", "due", "due_to", "nedeniyle", "yüzünden", "dolayı")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("advcl", "obl", "nmod", "prep", "p").contains(context.baseLabel(arc.label))).flatMap(arc => {
      val marker = context.caseMarker(arc.dependent).orElse(context.children(arc.dependent, Set("mark")).headOption.map(_.dependent.lemma))
      if (marker.exists(causeMarkers.contains)) {
        Some(relation("cause", marker.getOrElse("cause"), 0.8,
          Seq(PredicateArgument("effect", arc.head, "head"),
            PredicateArgument("cause", arc.dependent, arc.label)),
          evidence(name, arc)))
      }
      else None
    })
  }
}

class ComparisonRule extends RelationRule {
  override val name = "comparison"

  private val comparisonMarkers = Set("than", "as", "gibi", "kadar")

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => Set("obl", "nmod", "prep", "p").contains(context.baseLabel(arc.label))).flatMap(arc => {
      val marker = context.caseMarker(arc.dependent)
      if (marker.exists(comparisonMarkers.contains)) {
        Some(relation("comparison", marker.getOrElse("compare"), 0.7,
          Seq(PredicateArgument("base", arc.head, "head"),
            PredicateArgument("comparison", arc.dependent, arc.label)),
          evidence(name, arc)))
      }
      else None
    })
  }
}

class QuantifierRule extends RelationRule {
  override val name = "quantifier"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val quantityLabels = Set("nummod", "num", "number", "clf", "clas")
    context.arcs.filter(arc => quantityLabels.contains(arc.label) || quantityLabels.contains(context.baseLabel(arc.label))).map(arc => {
      relation("quantifies", "quantity", 0.85,
        Seq(PredicateArgument("quantity", arc.dependent, arc.label),
          PredicateArgument("entity", arc.head, "head")),
        evidence(name, arc))
    })
  }
}

class ClausalRelationRule extends RelationRule {
  override val name = "clausal"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    val complements = context.arcs.filter(arc => Set("ccomp", "xcomp", "pcomp").contains(context.baseLabel(arc.label))).map(arc => {
      relation("clausal_complement", arc.dependent.lemma, 0.8,
        Seq(PredicateArgument("head", arc.head, "head"),
          PredicateArgument("clause", arc.dependent, arc.label)),
        evidence(name, arc))
    })

    val adverbials = context.arcs.filter(arc => context.baseLabel(arc.label) == "advcl").map(arc => {
      relation("adverbial_clause", arc.dependent.lemma, 0.75,
        Seq(PredicateArgument("head", arc.head, "head"),
          PredicateArgument("clause", arc.dependent, arc.label)),
        evidence(name, arc))
    })

    complements ++ adverbials
  }
}

class AgentRule extends RelationRule {
  override val name = "agent"

  override def extract(context: RuleContext): Seq[ExtractedRelation] = {
    context.arcs.filter(arc => arc.label == "obl:agent").map(arc => {
      relation("agent_of", "agent", 0.85,
        Seq(PredicateArgument("event", arc.head, "head"),
          PredicateArgument("agent", arc.dependent, arc.label)),
        evidence(name, arc))
    })
  }
}
