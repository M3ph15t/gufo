//! One schema that admits what two schemas both admit.

use gufo_json::Value;

use super::classify::annotation;
use super::{Compiler, MAX_CONJUNCTIONS};
use crate::error::{Result, empty, invalid, possible};
use crate::{json, lexeme, string};

/// Whether `additionalProperties` is false.
fn is_closed(schema: &Value) -> bool {
    schema.get("additionalProperties").and_then(Value::as_bool) == Some(false)
}

/// The schema of a string format.
fn format_schema(name: &str) -> Result<Value> {
    let (pattern, cap) = string::format(name.as_bytes())?;
    let mut schema = json::object([("pattern", Value::String(pattern))])?;
    if cap != u32::MAX {
        json::append(&mut schema, "maxLength", json::number(f64::from(cap))?)?;
    }
    Ok(schema)
}

fn common_types(a: &Value, b: &Value) -> Result<Value> {
    let names = |kind: &'_ Value| match kind {
        Value::Array(names) => names.clone(),
        _ => vec![kind.clone()],
    };
    let mut common: Vec<Value> = Vec::new();
    let mut add = |name: &Value| {
        if !common.iter().any(|known| json::equal(known, name)) {
            common.push(name.clone());
        }
    };
    let others = names(b);
    for name in &names(a) {
        for other in &others {
            if json::equal(name, other) {
                add(name);
            } else if matches!(
                (json::text(name), json::text(other)),
                ("number", "integer") | ("integer", "number")
            ) {
                add(&Value::String("integer".to_owned()));
            }
        }
    }
    match common.len() {
        0 => empty("schema constraints have no common type"),
        1 => Ok(common.remove(0)),
        _ => Ok(Value::Array(common)),
    }
}

/// The tighter of two bounds that differ.
fn tighter(key: &str, a: &Value, b: &Value) -> Result<Value> {
    if !json::is_number(a) || !json::is_number(b) {
        return invalid("bounds must be numbers");
    }
    let (a, b) = (json::double(a), json::double(b));
    let lower = key.starts_with("min") || key == "exclusiveMinimum";
    json::number(if (lower && a < b) || (!lower && b < a) { b } else { a })
}

impl Compiler<'_> {
    pub(super) fn intersect(&self, left: &Value, right: &Value) -> Result<Value> {
        self.intersect_at(left, right, 0)
    }

    fn intersect_at(&self, left: &Value, right: &Value, depth: u32) -> Result<Value> {
        if depth > 64 {
            return invalid("schema intersection exceeds its reference budget");
        }
        self.conjunctions.set(self.conjunctions.get() + 1);
        if self.conjunctions.get() > MAX_CONJUNCTIONS {
            return invalid("schema intersection exceeds its resource budget");
        }
        let next = depth + 1;
        self.check_keys(left)?;
        self.check_keys(right)?;
        let follow = |schema: &Value, reference: &Value| {
            let siblings = json::without(schema, &["$ref", "$defs"])?;
            self.intersect_at(self.reference(reference)?, &siblings, next)
        };
        if let Some(reference) = left.get("$ref") {
            return self.intersect_at(&follow(left, reference)?, right, next);
        }
        if let Some(reference) = right.get("$ref") {
            return self.intersect_at(left, &follow(right, reference)?, next);
        }
        if let Some(any) = left.get("anyOf") {
            let siblings = json::without(left, &["anyOf"])?;
            let siblings = self.intersect_at(&siblings, right, next)?;
            let mut branches = Vec::new();
            for branch in json::items(any) {
                branches.extend(possible(self.intersect_at(&siblings, branch, next))?);
            }
            if branches.is_empty() {
                return empty("schema intersection is empty");
            }
            return json::object([("anyOf", Value::Array(branches))]);
        }
        if json::has(right, "anyOf") {
            return self.intersect_at(right, left, next);
        }
        if let (Some(known), Some(format)) = (left.get("format"), right.get("format"))
            && !json::equal(known, format)
        {
            let Value::String(name) = format else {
                return invalid("format must be a string");
            };
            let rest = json::without(right, &["format"])?;
            let right = self.intersect_at(&rest, &format_schema(name)?, next)?;
            return self.intersect_at(left, &right, next);
        }
        let mut result = left.clone();
        for (key, value) in json::members(right) {
            match left.get(key) {
                Some(known) if !annotation(key) => {
                    if !json::equal(known, value) {
                        let both = self.intersect_keyword(key, known, value, left, right, next)?;
                        json::set(&mut result, key, both)?;
                    }
                }
                _ => json::set(&mut result, key, value.clone())?,
            }
        }
        if let Some(properties) = result.get("properties") {
            let permits = |schema: &Value, name: &str| {
                !is_closed(schema)
                    || schema.get("properties").is_some_and(|fields| json::has(fields, name))
            };
            let allowed =
                json::filtered(properties, |name| permits(left, name) && permits(right, name))?;
            json::set(&mut result, "properties", allowed)?;
        }
        Ok(result)
    }

    /// Both values of one keyword of `left` and `right`, which differ.
    fn intersect_keyword(
        &self,
        key: &str,
        a: &Value,
        b: &Value,
        left: &Value,
        right: &Value,
        depth: u32,
    ) -> Result<Value> {
        match key {
            "minimum" | "exclusiveMinimum" | "minLength" | "minItems" | "maximum"
            | "exclusiveMaximum" | "maxLength" | "maxItems" => tighter(key, a, b),
            "multipleOf" => lexeme::common_multiple(a, b),
            "pattern" => match (a, b) {
                (Value::String(a), Value::String(b)) => {
                    Ok(Value::String(format!("(?=[\\s\\S]*(?:{a}))(?=[\\s\\S]*(?:{b}))")))
                }
                _ => invalid("pattern must be a string"),
            },
            "required" => match (a, b) {
                (Value::Array(a), Value::Array(b)) => {
                    let mut all = a.clone();
                    let more = b.iter().filter(|name| !a.iter().any(|n| json::equal(n, name)));
                    all.extend(more.cloned());
                    Ok(Value::Array(all))
                }
                _ => invalid("required must be an array"),
            },
            "enum" => match (a, b) {
                (Value::Array(a), Value::Array(b)) => {
                    let common = a.iter().filter(|v| b.iter().any(|other| json::equal(v, other)));
                    let common: Vec<Value> = common.cloned().collect();
                    if common.is_empty() {
                        return empty("enum intersection is empty");
                    }
                    Ok(Value::Array(common))
                }
                _ => invalid("enum must be an array"),
            },
            "type" => common_types(a, b),
            "items" => self.intersect_at(a, b, depth),
            "properties" => {
                if !json::is_object(a) || !json::is_object(b) {
                    return invalid("properties must be an object");
                }
                let mut properties = json::object([])?;
                for (name, child) in json::members(a) {
                    if let Some(other) = b.get(name) {
                        let child = self.intersect_at(child, other, depth)?;
                        json::append(&mut properties, name, child)?;
                    } else if !is_closed(right) {
                        json::append(&mut properties, name, child.clone())?;
                    }
                }
                for (name, child) in json::members(b) {
                    if !is_closed(left) && !json::has(a, name) {
                        json::append(&mut properties, name, child.clone())?;
                    }
                }
                Ok(properties)
            }
            "const" => empty("const intersection is empty"),
            _ => invalid(format!("incompatible schema constraints for {key}")),
        }
    }
}
