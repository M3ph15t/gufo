//! What a schema admits, read without compiling it.

use std::collections::{HashMap, HashSet};

use gufo_json::Value;

use super::{Compiler, MAX_DEPTH};
use crate::error::{Result, invalid, supported};
use crate::json;

/// Keywords that describe a schema without constraining its values (JSON
/// Schema 2020-12 core 8.1.1/8.3 and meta-data vocabulary 9), accepted even
/// in strict mode. The Vercel AI SDK always sends `$schema`. OpenAPI's
/// `discriminator`, which Pydantic writes, names the property a discriminated
/// `oneOf` already constrains.
pub fn annotation(key: &str) -> bool {
    matches!(
        key,
        "title"
            | "description"
            | "$schema"
            | "$comment"
            | "default"
            | "examples"
            | "deprecated"
            | "readOnly"
            | "writeOnly"
            | "discriminator"
    )
}

/// The members of `schema` that constrain values.
pub fn constraints(schema: &Value) -> Result<Value> {
    json::filtered(schema, |key| !annotation(key))
}

/// Unsupported applicators that admit fields outside `properties`. Ignoring
/// them must not turn a best-effort tool into a closed, empty object.
pub fn has_property_schemas(schema: &Value) -> bool {
    [
        "patternProperties",
        "dependentSchemas",
        "dependencies",
        "if",
        "then",
        "else",
        "oneOf",
        "allOf",
    ]
    .iter()
    .any(|key| schema.get(key).is_some_and(|value| json::size(value) != 0))
}

pub fn admits_extra_properties(schema: &Value) -> bool {
    has_property_schemas(schema)
        || schema.get("unevaluatedProperties").is_some_and(|value| value.as_bool() != Some(false))
}

pub fn closed_properties(schema: &Value, best_effort: bool) -> bool {
    if best_effort && admits_extra_properties(schema) {
        return false;
    }
    let refuses = |key| schema.get(key).and_then(Value::as_bool) == Some(false);
    if json::has(schema, "additionalProperties") {
        return refuses("additionalProperties");
    }
    best_effort && refuses("unevaluatedProperties")
}

pub fn is_object_type(kind: &Value) -> bool {
    match kind {
        Value::Array(names) => {
            !names.is_empty() && names.iter().all(|name| name.as_str() == Some("object"))
        }
        _ => kind.as_str() == Some("object"),
    }
}

/// The JSON kinds a value may have, as bits.
pub type Kinds = u8;
pub const STRING_KIND: Kinds = 1;
const OBJECT_KIND: Kinds = 1 << 5;
const ARRAY_KIND: Kinds = 1 << 4;
pub const ALL_KINDS: Kinds = (1 << 6) - 1;

const fn kind_of(value: &Value) -> Kinds {
    match value {
        Value::String(_) => STRING_KIND,
        Value::Number(_) => 1 << 1,
        Value::Bool(_) => 1 << 2,
        Value::Null => 1 << 3,
        Value::Array(_) => ARRAY_KIND,
        Value::Object(_) => OBJECT_KIND,
    }
}

fn kind_named(name: &Value) -> Kinds {
    match json::text(name) {
        "string" => STRING_KIND,
        "number" | "integer" => 1 << 1,
        "boolean" => 1 << 2,
        "null" => 1 << 3,
        "array" => ARRAY_KIND,
        "object" => OBJECT_KIND,
        _ => 0,
    }
}

/// Kinds computed for a union or intersection during one call, by schema and
/// the depth it was reached at. The result depends on these alone, so a
/// definition named many times, or by itself, is classified once per depth
/// instead of once per path.
type Memo = HashMap<(*const Value, usize), Kinds>;

impl<'a> Compiler<'a> {
    /// The kinds a parameter admits, as llama.cpp common/json-schema.cpp
    /// value_types() computes them: unions add, untyped schemas admit all.
    pub(super) fn value_kinds(&self, schema: &Value) -> Result<Kinds> {
        self.kinds(schema, 0, &mut Memo::new())
    }

    fn kinds(&self, schema: &Value, depth: usize, memo: &mut Memo) -> Result<Kinds> {
        if let Value::Bool(any) = schema {
            return Ok(if *any { ALL_KINDS } else { 0 });
        }
        if !json::is_object(schema) || depth > MAX_DEPTH {
            return Ok(ALL_KINDS);
        }
        if let Some(reference) = schema.get("$ref") {
            return match supported(self.reference(reference))? {
                Some(target) => self.kinds(target, depth + 1, memo),
                None => Ok(ALL_KINDS),
            };
        }
        if let Some(value) = schema.get("const") {
            return Ok(kind_of(value));
        }
        if let Some(Value::Array(values)) = schema.get("enum") {
            return Ok(values.iter().fold(0, |kinds, value| kinds | kind_of(value)));
        }
        match schema.get("type") {
            Some(Value::Array(names)) => {
                return Ok(names.iter().fold(0, |kinds, name| kinds | kind_named(name)));
            }
            Some(name) => return Ok(kind_named(name)),
            None => {}
        }
        let key = (std::ptr::from_ref(schema), depth);
        let choices =
            ["anyOf", "oneOf"].iter().find_map(|name| schema.get(name).and_then(Value::as_array));
        if let Some(choices) = choices {
            if let Some(&known) = memo.get(&key) {
                return Ok(known);
            }
            let mut kinds = 0;
            for choice in choices {
                kinds |= self.kinds(choice, depth + 1, memo)?;
            }
            memo.insert(key, kinds);
            return Ok(kinds);
        }
        if json::has(schema, "properties")
            || schema.get("additionalProperties").is_some_and(|extra| extra.as_bool() != Some(true))
        {
            return Ok(OBJECT_KIND);
        }
        if let Some(Value::Array(parts)) = schema.get("allOf") {
            if let Some(&known) = memo.get(&key) {
                return Ok(known);
            }
            let mut kinds = ALL_KINDS;
            for part in parts {
                kinds &= self.kinds(part, depth + 1, memo)?;
            }
            memo.insert(key, kinds);
            return Ok(kinds);
        }
        Ok(if json::has_any(schema, &["items", "prefixItems"]) {
            ARRAY_KIND
        } else if json::has_any(schema, &["pattern", "minLength", "maxLength"]) {
            STRING_KIND
        } else {
            ALL_KINDS
        })
    }

    /// An `anyOf` whose every branch is an object is an object too: agent
    /// frameworks send one branch per tool, Pydantic a discriminated `oneOf`.
    /// A branch without a type takes the object type of the schema around it.
    /// References make the schema a graph: each node is decided once, so the
    /// walk stays linear in the schema, not exponential in its depth.
    pub(super) fn is_object_root(&self, root: &'a Value) -> Result<bool> {
        self.object_root(root, false, 0, &mut HashMap::new())
    }

    fn object_root(
        &self,
        node: &'a Value,
        inherited: bool,
        depth: usize,
        known: &mut HashMap<(*const Value, bool, usize), bool>,
    ) -> Result<bool> {
        let mut schema = node;
        let mut seen = HashSet::new();
        while let Some(reference) = schema.get("$ref") {
            if !seen.insert(std::ptr::from_ref(schema)) {
                return invalid("root reference cycle");
            }
            schema = self.reference(reference)?;
        }
        if depth > 16 || !json::is_object(schema) {
            return Ok(false);
        }
        let key = (std::ptr::from_ref(schema), inherited, depth);
        if let Some(&known) = known.get(&key) {
            return Ok(known);
        }
        let kind = schema.get("type");
        let object = kind.is_some() || inherited;
        let is_object = if kind.is_some_and(|kind| !is_object_type(kind)) {
            false
        } else {
            let any = match (schema.get("anyOf"), schema.get("oneOf")) {
                (None, Some(one)) if self.is_discriminated(one, object)? => Some(one),
                (any, _) => any,
            };
            match any {
                None => object,
                Some(any) => {
                    let mut all = json::is_array(any) && json::size(any) != 0;
                    for branch in json::items(any) {
                        all = all && self.object_root(branch, object, depth + 1, known)?;
                    }
                    all
                }
            }
        };
        known.insert(key, is_object);
        Ok(is_object)
    }

    /// The schema behind plain references, or `None` when a reference has
    /// sibling constraints, is malformed or cycles.
    fn resolved<'s>(&'s self, schema: &'s Value) -> Result<Option<&'s Value>> {
        let mut result = schema;
        let mut seen = HashSet::new();
        while let Some(reference) = result.get("$ref") {
            let plain = json::members(result).iter().all(|(key, _)| plain_beside_reference(key));
            if !seen.insert(std::ptr::from_ref(result)) || !plain {
                return Ok(None);
            }
            match supported(self.reference(reference))? {
                Some(target) => result = target,
                None => return Ok(None),
            }
        }
        Ok(Some(result))
    }

    /// Whether the branches of `choices` are objects that each require one
    /// property whose const or enum values no other branch shares: a
    /// discriminated union, as Pydantic and one-branch-per-tool frameworks
    /// write it. No value can match two branches, so a `oneOf` of them admits
    /// exactly what the same `anyOf` admits.
    fn is_discriminated(&self, choices: &Value, object: bool) -> Result<bool> {
        let Some(choices) = choices.as_array().filter(|choices| !choices.is_empty()) else {
            return Ok(false);
        };
        let mut branches = Vec::with_capacity(choices.len());
        for choice in choices {
            let Some(branch) = self.resolved(choice)?.filter(|branch| json::is_object(branch))
            else {
                return Ok(false);
            };
            if !branch.get("type").map_or(object, is_object_type) {
                return Ok(false);
            }
            branches.push(branch);
        }
        let Some(Value::Array(names)) = branches[0].get("required") else {
            return Ok(false);
        };
        for name in names.iter().filter(|name| json::is_string(name)) {
            if self.discriminates(&branches, name)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Whether every branch requires the property `name`, with values of its
    /// own.
    fn discriminates(&self, branches: &[&Value], name: &Value) -> Result<bool> {
        let mut tags: Vec<&[Value]> = Vec::with_capacity(branches.len());
        for branch in branches {
            let required = branch
                .get("required")
                .is_some_and(|names| json::items(names).iter().any(|n| json::equal(n, name)));
            let property =
                branch.get("properties").and_then(|properties| properties.get(json::text(name)));
            let Some(property) = property.filter(|_| required) else {
                return Ok(false);
            };
            let Some(schema) = self.resolved(property)?.filter(|s| json::is_object(s)) else {
                return Ok(false);
            };
            match (schema.get("const"), schema.get("enum")) {
                (Some(value), _) => tags.push(std::slice::from_ref(value)),
                (None, Some(Value::Array(values))) if !values.is_empty() => tags.push(values),
                _ => return Ok(false),
            }
        }
        if tags.iter().map(|values| values.len()).sum::<usize>() > 1000 {
            return Ok(false);
        }
        Ok(tags.iter().enumerate().all(|(i, values)| {
            let mut others = tags[i + 1..].iter().flat_map(|others| others.iter());
            !others.any(|other| values.iter().any(|value| json::equal(value, other)))
        }))
    }

    pub(super) fn is_discriminated_one_of(&self, schema: &Value) -> Result<bool> {
        match schema.get("oneOf") {
            Some(one) if !json::has(schema, "anyOf") => {
                self.is_discriminated(one, schema.get("type").is_some_and(is_object_type))
            }
            _ => Ok(false),
        }
    }

    /// The schema behind the references of a tool's root or parameter, or
    /// `None` when something beside a reference constrains it further.
    pub(super) fn native_schema(&self, original: &'a Value) -> Result<Option<&'a Value>> {
        let mut schema = original;
        let mut kind: Option<&Value> = None;
        let mut seen = HashSet::new();
        while let Some(reference) = schema.get("$ref") {
            if !seen.insert(std::ptr::from_ref(schema)) {
                return Ok(None);
            }
            for (key, value) in json::members(schema) {
                if plain_beside_reference(key) {
                    continue;
                }
                if self.mode.strict {
                    return Ok(None);
                }
                if key == "$id" || key == "definitions" {
                    continue;
                }
                if key != "type" || kind.is_some_and(|kind| !json::equal(kind, value)) {
                    return Ok(None);
                }
                kind = Some(value);
            }
            schema = self.reference(reference)?;
        }
        let agrees = kind.is_none_or(|kind| {
            schema.get("type").is_some_and(|declared| json::equal(kind, declared))
        });
        Ok(agrees.then_some(schema))
    }
}

fn plain_beside_reference(key: &str) -> bool {
    key == "$ref" || key == "$defs" || annotation(key)
}
