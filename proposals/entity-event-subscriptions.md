# RESO EntityEvent Subscriptions and Filtering Endorsement

| **RCP** | 49 |
| :--- | :--- |
| **Version** | **1.0.0** |
| **Authors** | Joshua Darnell ([RESO](mailto:josh@reso.org)) |
| **Specification** | [Issue #142](https://github.com/RESOStandards/transport/issues/142) |
| **Status** | IN PROGRESS |
| **Date Ratified** | TBD |
| **Dependencies** | [Data Dictionary 2.0+](https://dd.reso.org/DD2.0/EntityEvent/) (the EntityEvent Resource)<br />Data Dictionary 2.3 (the `EventTypes` field and the `EntityEventTypes` lookup, for a producer that serves them)<br />[RCP-27 EntityEvent Resource and Replication Model 1.0.0+](./entity-events.md)<br />[RCP-28 Push Replication Using Webhooks 1.1.0+](./webhooks.md) (payloads, Polite Behavior and signed requests)<br />[RCP-10 Web API Add/Edit 2.0.0+](./web-api-add-edit.md) (create, update and delete)<br />[RCP-25 RESO Common Format](./reso-common-format.md) (the payload of a delivery)<br />[Web API Core 2.1.0+](./web-api-core.md) (`$filter` and the `any` lambda operator on string collections)<br />[OData 4.01](https://docs.oasis-open.org/odata/odata/v4.01/odata-v4.01-part1-protocol.html)<br />[Standard Webhooks 1.0.0](https://github.com/standard-webhooks/standard-webhooks/blob/3d65b1824b6697f05a5a4584e7062bd23512fc8e/spec/standard-webhooks.md) (signatures and endpoint verification)<br />Data Dictionary Workgroup adoption of the EntityEventSubscription Resource ([Section 6](#proposed-data-dictionary-elements)) |
| **Related Links** | [Discussion #91: Subscriptions and Filtering](https://github.com/RESOStandards/transport/discussions/91)<br />[Discussion #144: Webhook Push Bearer Token Spec](https://github.com/RESOStandards/transport/discussions/144) |

The keywords "MUST", "MUST NOT", "SHOULD", "SHOULD NOT" and "MAY" in this document are to be interpreted as described in [RFC 2119](https://www.rfc-editor.org/rfc/rfc2119).

<br /><br />

# RESO End User License Agreement (EULA)

This End User License Agreement (the "EULA") is entered into by and between the Real Estate Standards Organization ("RESO") and the person or entity ("End User") that is downloading or otherwise obtaining the product associated with this EULA ("RESO Product"). This EULA governs End Users use of the RESO Product and End User agrees to the terms of this EULA by downloading or otherwise obtaining or using the RESO Product.

<br /><br />

# Table of Contents
- [Summary of Changes](#summary-of-changes)
- [Introduction](#introduction)
- [Section 1: Purpose](#section-1-purpose)
- [Section 2: Specification](#section-2-specification)
  - [Section 2.1: Roles](#section-21-roles)
  - [Section 2.2: EventTypes in the EntityEvent Resource](#section-22-eventtypes-in-the-entityevent-resource)
  - [Section 2.3: Filtering on EventTypes](#section-23-filtering-on-eventtypes)
  - [Section 2.4: EntityEventSubscription Resource](#section-24-entityeventsubscription-resource)
  - [Section 2.5: Creating, Updating and Deleting Subscriptions](#section-25-creating-updating-and-deleting-subscriptions)
  - [Section 2.6: Starting and Stopping a Subscription](#section-26-starting-and-stopping-a-subscription)
  - [Section 2.7: Pulling Events Through a Subscription](#section-27-pulling-events-through-a-subscription)
  - [Section 2.8: Pushing Events Through a Subscription](#section-28-pushing-events-through-a-subscription)
  - [Section 2.9: Signing Deliveries](#section-29-signing-deliveries)
  - [Section 2.10: Credentials for the Callback](#section-210-credentials-for-the-callback)
  - [Section 2.11: Endpoint Verification](#section-211-endpoint-verification)
  - [Section 2.12: Failed Deliveries and Retries](#section-212-failed-deliveries-and-retries)
- [Section 3: Certification](#section-3-certification)
- [Section 4: Contributors](#section-4-contributors)
- [Section 5: References](#section-5-references)
- [Section 6: Appendices](#section-6-appendices)
- [Section 7: License](#section-7-license)

<br /><br />

# Summary of Changes

This is a new endorsement, version 1.0.0. Everything in it is an addition. Its requirements apply only to the subscriptions it defines. Some of them are stricter than what RCP-28 asks of a producer that pushes events without a subscription; RCP-28 itself is unchanged apart from the optional section named below, and a system that conforms to RCP-27 or RCP-28 today still does.

* Uses the **`EventTypes`** field of the EntityEvent Resource, a Data Dictionary element with the `EntityEventTypes` lookup, and defines how it is served and filtered: with the OData `any` lambda operator, so a consumer can ask for events by kind.
* Adds the **EntityEventSubscription Resource**: a saved filter and position on the EntityEvent Resource that a consumer creates, reads, updates and deletes with the Add/Edit actions of RCP-10, and starts and stops with `ActiveYN`.
* Defines **pull through a subscription**: a subscription without a `CallbackUrl` is read by the consumer, in the EntityEvent shape.
* Defines **push through a subscription**: a subscription with a `CallbackUrl` is delivered as webhook requests in the shape of RCP-28, in order, with retries.
* Requires every pushed delivery to be **signed with HMAC-SHA256**, following the Standard Webhooks specification. The producer creates the signing secret and returns it once.
* Requires the producer to **verify the callback endpoint** before the first delivery and to refuse callback addresses that are not publicly reachable.
* RCP-27 is unchanged. RCP-28 gains signed requests as an optional feature in its version 1.1.0. Deliveries made under this endorsement are always signed.
* The EntityEventSubscription Resource and its fields are proposals to the Data Dictionary Workgroup, which decides whether and how they are added ([Section 6](#proposed-data-dictionary-elements)). `EventTypes` is not defined here: it is the Data Dictionary's.

<br /><br />

# Introduction

The EntityEvent Resource ([RCP-27](./entity-events.md)) gives a consumer an ordered log of what changed in a producer's system. [RCP-28](./webhooks.md) lets a producer push those events to a consumer's API instead of waiting to be polled.

Two things are missing. A consumer that wants only some events, for example canceled open houses, has no standard way to ask for them, because an event says which record changed and not what kind of change it was. And RCP-28 does not say how a push feed is created, changed, stopped or removed, or how a consumer receiving a request can tell that it came from the producer.

At the Summer 2023 Developers Workshop the group asked for event types on the EntityEvent Resource and discussed a new resource to manage subscriptions ([Discussion #91](https://github.com/RESOStandards/transport/discussions/91)). The Transport Workgroup has since separated `EventTypes` from this proposal into a Data Dictionary request, with the lookup name `EntityEventTypes`. The later discussion of credentials ([Discussion #144](https://github.com/RESOStandards/transport/discussions/144)) led to signing: four large webhook providers were shown to send no `Authorization` header to the receiver and to sign each request instead, and signatures were then stated as an addition to this proposal and to RCP-28 ([Issue #142](https://github.com/RESOStandards/transport/issues/142)).

This endorsement specifies those pieces together. It does not design a signature scheme of its own: it adopts the [Standard Webhooks](https://www.standardwebhooks.com/) specification, an open specification under the Apache License 2.0 with published libraries in nine languages, so a consumer can verify a RESO delivery with tools it might already use.

<br /><br />

# Section 1: Purpose

This endorsement addresses the following:

1. **Filtering by kind of event.** Some consumers want only a subset of the events available, and the fields RCP-27 defines for an event do not say what kind of event it was.
2. **Managing a feed.** There is no standard way to create, change, stop, resume or remove an EntityEvent feed, or to tell two feeds apart when they arrive at the same destination.
3. **Remembering a position.** A consumer has to keep its own place in the log and rebuild its query each time it reads.
4. **Trusting a delivery.** A consumer that receives a webhook request cannot confirm that the producer sent it, that it was not altered or that it is not an old request sent again.
5. **Protecting the producer.** A producer that calls any URL a client registers can be made to call systems inside its own network.

It does so with an `EventTypes` field and its filter, an EntityEventSubscription Resource managed through the existing Add/Edit actions, pull and push delivery through a subscription, HMAC signatures on every pushed delivery and verification of the callback endpoint.

<br /><br />

# Section 2: Specification

## Section 2.1: Roles

The terms are those of RCP-27 and RCP-28.

* The **producer** hosts the EntityEvent Resource and the EntityEventSubscription Resource, and sends deliveries.
* The **consumer** creates subscriptions and receives their events, by reading them or by hosting the endpoint that deliveries are sent to.
* A **delivery** is one HTTP request from the producer to a subscription's `CallbackUrl`. A **message** is the content of a delivery: one event or a batch of events. A message that is sent again after a failure is the same message in a new delivery.

A producer MUST provide the EntityEvent Resource as RCP-27 defines it. The examples use `https://api.reso.org` as the producer's service root, the service root RCP-10 assumes in its examples.

## Section 2.2: EventTypes in the EntityEvent Resource

`EventTypes` is a field of the EntityEvent Resource that says what kinds of event occurred. It is a Data Dictionary element, and this proposal does not define it. The Transport Workgroup separated it from this proposal into a Data Dictionary request, by a motion at its meeting of September 14, 2026, for Data Dictionary 2.3. The Data Dictionary holds the definitions of the field and of its values; they are named here so the rest of this document can refer to them.

| Resource | Field | Type | Lookup Status | Lookup |
| :--- | :--- | :--- | :--- | :--- |
| EntityEvent | EventTypes | String List, Multi | Open with Enumerations | EntityEventTypes |

The standard values of `EntityEventTypes` are Canceled, Delete Compliance and Delete Fraud.

Because the lookup is Open with Enumerations, a producer MAY also use values of its own. The lookup's name differs from the field's because the Data Dictionary already has a lookup named `EventType`, used by the InternetTracking Resource for the type of event being tracked there.

The reference metadata published for Data Dictionary 2.0 and 2.1 does not carry `EventTypes`. A producer on one of those versions that serves the field serves it as a local field, which the RCP-27 testing rules ignore.

This proposal adds the following to what the Data Dictionary defines. A producer MAY serve `EventTypes`. A producer that serves it:

* MUST declare it in its metadata as a multi-valued enumeration in one of the forms Web API Core defines for the String List, Multi data type. `Collection(Edm.String)` is the form Web API Core asks new implementations to use, and the form the examples show.
* MUST return a collection for every event. An event that has no event types has the empty collection, `[]`, never null. In OData, the value of a collection-valued property is always a collection, which can be empty (OData CSDL, Section 7.2.1).
* MUST return the same `EventTypes` each time the same `EntityEventSequence` is requested, as RCP-27 requires for `ResourceName` and `ResourceRecordKey`.

`EventTypes` describes the event. It does not replace reading the record: as RCP-27 describes, the consumer retrieves the record with its own authorization, and what it is permitted to see is decided then.

The following shows how a producer that uses the string form declares the field. It is the EntityEvent entity type of RESO's Data Dictionary 2.1 reference metadata, which has four properties, with `EventTypes` added as a fifth:

```xml
<EntityType Name="EntityEvent">
  <Key>
    <PropertyRef Name="EntityEventSequence"/>
  </Key>
  <Property Name="EntityEventSequence" Type="Edm.Int64"/>
  <Property Name="ResourceName" Type="Edm.String" MaxLength="255"/>
  <Property Name="ResourceRecordKey" Type="Edm.String" MaxLength="255"/>
  <Property Name="ResourceRecordUrl" Type="Edm.String" MaxLength="8000"/>
  <Property Name="EventTypes" Type="Collection(Edm.String)" Nullable="false">
    <Annotation Term="RESO.OData.Metadata.LookupName" String="EntityEventTypes"/>
  </Property>
</EntityType>
```

## Section 2.3: Filtering on EventTypes

A producer that serves `EventTypes` MUST support `$filter` on it with the `any` lambda operator and the `eq` operator, alone and joined by `and` to comparisons on `EntityEventSequence` and `ResourceName`. The `any` operator is true when the expression is true for at least one member of the collection, so it is always false for an event with no event types (OData URL Conventions, Section 5.1.1.13.1).

**REQUEST**
```
GET https://api.reso.org/EntityEvent?$filter=EntityEventSequence gt 100 and ResourceName eq 'OpenHouse' and EventTypes/any(EventType: EventType eq 'Canceled')
  OData-Version: 4.01
  Accept: application/json
```

**RESPONSE**
```
HTTP/2 200 OK
  OData-Version: 4.01
  Content-Type: application/json
```
```json
{
  "@odata.context": "https://api.reso.org/$metadata#EntityEvent",
  "value": [
    {
      "EntityEventSequence": 101,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "21",
      "EventTypes": ["Canceled"]
    },
    {
      "EntityEventSequence": 104,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "539",
      "EventTypes": ["Canceled"]
    },
    {
      "EntityEventSequence": 110,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "1239",
      "EventTypes": ["Canceled"]
    }
  ]
}
```

Because `EventTypes` is a collection, one filter can name several event types, for example `EventTypes/any(EventType: EventType eq 'Canceled' or EventType eq 'Delete Fraud')`.

## Section 2.4: EntityEventSubscription Resource

A subscription is a saved filter and a position on the EntityEvent Resource. The consumer either reads the events of the subscription ([Section 2.7](#section-27-pulling-events-through-a-subscription)) or has the producer send them to a URL ([Section 2.8](#section-28-pushing-events-through-a-subscription)).

A producer MUST declare a resource named `EntityEventSubscription` in its metadata, with at least the following fields.

| Field | Type | Nullable | Max length | Lookup | Definition |
| :--- | :--- | :--- | :--- | :--- | :--- |
| EntityEventSubscriptionKey | String | No | 255 | | The unique identifier of the subscription in the producer's system. |
| EntityEventFilter | String | Yes | 8000 | | The filter that selects the events of the subscription, in the OData $filter format over the EntityEvent Resource. |
| EntityEventSequence | Number | No | | | The EntityEventSequence of the last event the consumer received through the subscription. |
| CallbackUrl | String | Yes | 8000 | | The Uniform Resource Locator (URL) that the producer sends the events of the subscription to. |
| CallbackCredentialId | String | Yes | 255 | | The identifier of the credentials, established with the producer outside this resource, that the producer presents to the CallbackUrl. |
| EntityEventSource | String | Yes | 255 | | The consumer's label for the subscription, which the producer sends with each delivery. |
| ActiveYN | Boolean | No | | | Indicates whether or not the subscription is started. |
| SigningSecret | String | Yes | | | The secret that signs the deliveries of the subscription, present only in the response that creates or replaces it. |
| ModificationTimestamp | Timestamp | No | | | The date/time the subscription was last modified. |
| EntityEvents | Collection | | | | The events of the subscription that follow its EntityEventSequence. An expansion whose source is the EntityEvent Resource. |

The maximum lengths are suggestions that follow Data Dictionary fields of the same kind: 8000 for a filter (`SearchQuery` of the SavedSearch Resource) and for a URL (`ResourceRecordUrl`), 255 for a key or a label.

`EntityEventSubscriptionKey` is the key of the resource. The producer assigns it, it is local to the producer and it is resolved against the producer's EntityEventSubscription Resource: `https://api.reso.org/EntityEventSubscription('12345')`. This proposal introduces no identifier that spans systems.

**Filter.** `EntityEventFilter` is any `$filter` expression the producer accepts on its EntityEvent Resource, without the sequence number: the expression MUST NOT refer to `EntityEventSequence`, because the position of the subscription is carried by its own `EntityEventSequence` field. A producer MUST accept in `EntityEventFilter` a comparison of `ResourceName` with `eq`, and, when it serves `EventTypes`, the `any` expression of Section 2.3, each alone and the two joined by `and`. A null `EntityEventFilter` selects every event the consumer is permitted to read.

**Position.** `EntityEventSequence` is the position of the subscription. The events of a subscription are the events that match its filter and have an `EntityEventSequence` greater than its position. When the position names a sequence that is not available, for example because the producer compacts its log as RCP-27 allows, the producer MUST continue the subscription with the first later event that is available.

**Ownership.** A subscription belongs to the client whose authorization created it. A producer MUST NOT return a subscription to, or accept a change to it from, any other client, unless the producer has authorized that client to administer subscriptions; to any other client the subscription does not exist, and the response is `404 Not Found`. A producer MUST deliver through a subscription only the events its owner is permitted to read from the EntityEvent Resource at the time of delivery. A subscription never widens what a consumer can see.

The entity type:

```xml
<EntityType Name="EntityEventSubscription">
  <Key>
    <PropertyRef Name="EntityEventSubscriptionKey"/>
  </Key>
  <Property Name="EntityEventSubscriptionKey" Type="Edm.String" MaxLength="255"/>
  <Property Name="EntityEventFilter" Type="Edm.String" MaxLength="8000"/>
  <Property Name="EntityEventSequence" Type="Edm.Int64" Nullable="false"/>
  <Property Name="CallbackUrl" Type="Edm.String" MaxLength="8000"/>
  <Property Name="CallbackCredentialId" Type="Edm.String" MaxLength="255"/>
  <Property Name="EntityEventSource" Type="Edm.String" MaxLength="255"/>
  <Property Name="ActiveYN" Type="Edm.Boolean" Nullable="false"/>
  <Property Name="SigningSecret" Type="Edm.String"/>
  <Property Name="ModificationTimestamp" Type="Edm.DateTimeOffset" Precision="27" Nullable="false"/>
  <NavigationProperty Name="EntityEvents" Type="Collection(org.reso.metadata.EntityEvent)"/>
</EntityType>
```

## Section 2.5: Creating, Updating and Deleting Subscriptions

Subscriptions are created, updated and deleted with the Create, Update and Delete actions of [RCP-10](./web-api-add-edit.md). Its requests, response representations, headers and error responses apply as written there, and a producer MUST implement all three actions for the EntityEventSubscription Resource. This section adds only what is specific to subscriptions.

**Create.** The consumer sends the fields it wants to set. Every field is optional.

* When `EntityEventSequence` is omitted, the producer MUST set it to the `EntityEventSequence` of the most recent event in its log at the time of the request, or to `0` when the log is empty, so the subscription begins with the next event. A consumer that wants every event it is permitted to read sends `0`.
* When `ActiveYN` is omitted, the producer MUST set it to `true` for a subscription without a `CallbackUrl` and to `false` for a subscription with one. A subscription with a `CallbackUrl` is always created stopped, because the consumer cannot answer for its endpoint until it holds the signing secret ([Section 2.11](#section-211-endpoint-verification)); a producer MUST refuse a create request that has a `CallbackUrl` and sets `ActiveYN` to `true`.
* The producer assigns `EntityEventSubscriptionKey` and `ModificationTimestamp`.
* The consumer never chooses the signing secret. A producer MUST refuse a create or update request that carries a `SigningSecret` other than null.
* The response to a request that creates or replaces a signing secret MUST be the representation of the subscription, with the secret in `SigningSecret`, whatever the `Prefer` header asks for. A service MAY apply the `return=minimal` preference and is not obliged to (OData Protocol, Section 8.2.8.7), and a minimal response has no body to carry the secret.

**REQUEST**
```
POST https://api.reso.org/EntityEventSubscription
  OData-Version: 4.01
  Content-Type: application/json
  Accept: application/json
  Prefer: return=representation
```
```json
{
  "EntityEventFilter": "ResourceName eq 'OpenHouse' and EventTypes/any(EventType: EventType eq 'Canceled')",
  "EntityEventSequence": 103,
  "CallbackUrl": "https://my.api.com/feeds",
  "EntityEventSource": "OpenHouse Canceled"
}
```

**RESPONSE**
```
HTTP/2 201 Created
  OData-Version: 4.01
  EntityId: "12345"
  Location: https://api.reso.org/EntityEventSubscription('12345')
  Content-Type: application/json
  Preference-Applied: return=representation
```
```json
{
  "@odata.context": "https://api.reso.org/$metadata#EntityEventSubscription/$entity",
  "@odata.id": "https://api.reso.org/EntityEventSubscription('12345')",
  "@odata.editLink": "https://api.reso.org/EntityEventSubscription('12345')",
  "@odata.etag": "W/\"MjAxOC0wMS0yM1QwODo1Njo0NS4yMi0wODowMA==\"",
  "EntityEventSubscriptionKey": "12345",
  "EntityEventFilter": "ResourceName eq 'OpenHouse' and EventTypes/any(EventType: EventType eq 'Canceled')",
  "EntityEventSequence": 103,
  "CallbackUrl": "https://my.api.com/feeds",
  "CallbackCredentialId": null,
  "EntityEventSource": "OpenHouse Canceled",
  "ActiveYN": false,
  "SigningSecret": "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw",
  "ModificationTimestamp": "2026-12-03T15:45:00Z"
}
```

**Update.** The consumer changes a subscription with a `PATCH` request to its URL, as RCP-10 defines. The consumer can change `EntityEventFilter`, `EntityEventSequence`, `CallbackUrl`, `CallbackCredentialId`, `EntityEventSource` and `ActiveYN`, and can ask for a new signing secret ([Section 2.9](#section-29-signing-deliveries)). Setting `EntityEventSequence` moves the position: back to receive events again, or forward to skip them. A started subscription continues from the new position, and a message that was already on its way can still arrive.

The producer also changes a started subscription as it delivers ([Section 2.8](#section-28-pushing-events-through-a-subscription)), so an ETag the consumer holds can be out of date. As OData defines for `If-Match`, the producer answers an update whose ETag no longer matches with `412 Precondition Failed` (OData Protocol, Section 8.2.4); the consumer then reads the subscription again.

**Delete.** The consumer removes a subscription with a `DELETE` request to its URL. The producer MUST stop delivering as soon as the subscription is deleted and discards its signing secret.

**Errors.** A producer MUST refuse, with `400 Bad Request` and the error response of RCP-10, a create or update request in which:

* `EntityEventFilter` is not a filter the producer can evaluate on its EntityEvent Resource, or refers to `EntityEventSequence`. The `target` in `details` is `EntityEventFilter`.
* `CallbackUrl` is not acceptable under [Section 2.11](#section-211-endpoint-verification). The `target` is `CallbackUrl`.
* `SigningSecret` is present and not null. The `target` is `SigningSecret`.
* `ActiveYN` cannot be set as requested. The `target` is `ActiveYN`, or `CallbackUrl` when the endpoint did not pass verification.

A request that is refused changes nothing.

## Section 2.6: Starting and Stopping a Subscription

`ActiveYN` says whether a subscription is started. The consumer stops a subscription by updating `ActiveYN` to `false` and starts it by updating `ActiveYN` to `true`.

* While a subscription is stopped, the producer MUST NOT deliver its events, by push or by pull.
* A stopped subscription keeps its filter, its position and its signing secret. When it is started, it continues with the events after its position. Events are not lost while a subscription is stopped: they remain in the EntityEvent Resource.
* Starting a subscription that has a `CallbackUrl` requires the endpoint to pass verification first ([Section 2.11](#section-211-endpoint-verification)). When it does not pass, the producer MUST refuse the update and the subscription stays stopped.
* The producer stops a subscription itself, by setting `ActiveYN` to `false`, in the cases Sections 2.11 and 2.12 name. A producer MUST NOT start a subscription: only its owner does.

**REQUEST**
```
PATCH https://api.reso.org/EntityEventSubscription('12345')
  OData-Version: 4.01
  Content-Type: application/json
  Accept: application/json
  If-Match: W/"MjAxOC0wMS0yM1QwODo1Njo0NS4yMi0wODowMA=="
  Prefer: return=representation
```
```json
{
  "ActiveYN": true
}
```

**RESPONSE**
```
HTTP/2 200 OK
  OData-Version: 4.01
  EntityId: "12345"
  Location: https://api.reso.org/EntityEventSubscription('12345')
  Content-Type: application/json
  Preference-Applied: return=representation
```
```json
{
  "@odata.context": "https://api.reso.org/$metadata#EntityEventSubscription/$entity",
  "@odata.id": "https://api.reso.org/EntityEventSubscription('12345')",
  "@odata.editLink": "https://api.reso.org/EntityEventSubscription('12345')",
  "@odata.etag": "W/\"ABCxOC0wMS0yM1QwODo1Njo0NS4yMi0wODowMA==\"",
  "EntityEventSubscriptionKey": "12345",
  "EntityEventFilter": "ResourceName eq 'OpenHouse' and EventTypes/any(EventType: EventType eq 'Canceled')",
  "EntityEventSequence": 103,
  "CallbackUrl": "https://my.api.com/feeds",
  "CallbackCredentialId": null,
  "EntityEventSource": "OpenHouse Canceled",
  "ActiveYN": true,
  "SigningSecret": null,
  "ModificationTimestamp": "2026-12-03T15:50:00Z"
}
```

## Section 2.7: Pulling Events Through a Subscription

`CallbackUrl` is optional. A subscription without one is a saved filter and position that the consumer reads.

The consumer reads the events of a subscription by requesting its `EntityEvents` navigation property, which OData defines as the source entity's URL followed by a forward slash and the name of the navigation property (OData Protocol, Section 11.2.7). A producer MUST support this request for every subscription, with or without a `CallbackUrl`.

* The response MUST be a collection of EntityEvent records in the form the EntityEvent Resource returns them: the events of the subscription, in ascending order of `EntityEventSequence`. When there are no such events, the response is the empty collection.
* The producer pages the response as it pages the EntityEvent Resource, where RCP-27 has `@odata.nextLink` present until all the data is returned. The consumer follows `@odata.nextLink` until none is returned.
* Reading does not move the position. The consumer moves it, when it has processed what it read, by updating `EntityEventSequence` to the last sequence it processed. A consumer that reads again without moving the position receives the same events again.
* For a stopped subscription, the producer MUST answer with an HTTP `4XX` status code and SHOULD use `409 Conflict`, the status code for a request that conflicts with the current state of the resource. This rule is this endorsement's own.

**REQUEST**
```
GET https://api.reso.org/EntityEventSubscription('67890')/EntityEvents
  OData-Version: 4.01
  Accept: application/json
```

**RESPONSE**
```
HTTP/2 200 OK
  OData-Version: 4.01
  Content-Type: application/json
```
```json
{
  "@odata.context": "https://api.reso.org/$metadata#EntityEvent",
  "value": [
    {
      "EntityEventSequence": 104,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "539",
      "EventTypes": ["Canceled"]
    },
    {
      "EntityEventSequence": 110,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "1239",
      "EventTypes": ["Canceled"]
    }
  ]
}
```

The consumer then records that it has processed the events through 110.

**REQUEST**
```
PATCH https://api.reso.org/EntityEventSubscription('67890')
  OData-Version: 4.01
  Content-Type: application/json
  Accept: application/json
  Prefer: return=minimal
```
```json
{
  "EntityEventSequence": 110
}
```

**RESPONSE**
```
HTTP/2 204 No Content
  OData-Version: 4.01
  EntityId: "67890"
  Preference-Applied: return=minimal
```

## Section 2.8: Pushing Events Through a Subscription

When a subscription has a `CallbackUrl` and is started, the producer MUST send its events to that URL.

**What is sent.** Each delivery is an HTTP `POST` request with an EntityEvent payload in the shape RCP-28 defines: one event, or a batch of events in `value`, in RESO Common Format with `@reso.context`. A producer MUST send EntityEvent records only: the fields of its EntityEvent Resource, including `EventTypes` and `ResourceRecordUrl` when it serves them. A delivery MUST NOT carry the data of the record the event refers to. The consumer retrieves the record from the producer with its own authorization, as RCP-27 describes, so access is decided when the record is read and not when the event is sent.

**Order.** A producer MUST send the events of a subscription in ascending order of `EntityEventSequence`, within a message and from one message to the next, and MUST NOT send a message until every earlier message of the subscription has succeeded. One endpoint that fails holds back only its own subscription.

**Success.** A delivery succeeds when the response has a `2xx` status code, and fails in every other case, including a timeout and a connection that cannot be made. After a delivery succeeds, the producer MUST set the subscription's `EntityEventSequence` to the highest `EntityEventSequence` in the message, so the subscription always shows how far delivery has reached.

**More than once.** A response can be lost after the consumer has accepted a message, and the producer then sends the message again. A consumer SHOULD treat an `EntityEventSequence` it has already processed, or a `webhook-id` it has already seen, as a repeat. As RCP-28 says, a consumer SHOULD accept and queue events as they arrive and process them afterward.

**Headers.** Every delivery carries:

| Header | Value |
| :--- | :--- |
| `Content-Type` | `application/json` |
| `webhook-id`, `webhook-timestamp`, `webhook-signature` | As [Section 2.9](#section-29-signing-deliveries) defines. |
| `EntityEventSource` | The subscription's `EntityEventSource`, when it has one. This is the consumer label of RCP-28. |
| `Authorization` | The credentials `CallbackCredentialId` names, when the subscription has one ([Section 2.10](#section-210-credentials-for-the-callback)). |

A producer MUST send the `EntityEventSource` header on every delivery of a subscription whose `EntityEventSource` is not null.

**REQUEST**
```
POST https://my.api.com/feeds
  Content-Type: application/json
  EntityEventSource: OpenHouse Canceled
  webhook-id: msg_12345_104_110
  webhook-timestamp: 1796313600
  webhook-signature: v1,fmfrMBUoQVzNeI2BU4apxpp+T9lgnODooj4ntDUJ+s4=
```
```json
{"@reso.context":"urn:reso:metadata:2.0:resource:entityevent","value":[{"EntityEventSequence":104,"ResourceName":"OpenHouse","ResourceRecordKey":"539","EventTypes":["Canceled"]},{"EntityEventSequence":110,"ResourceName":"OpenHouse","ResourceRecordKey":"1239","EventTypes":["Canceled"]}]}
```

**RESPONSE**
```
HTTP/2 200
```

## Section 2.9: Signing Deliveries

Every delivery made under this endorsement is signed. The scheme is the symmetric signature scheme of [Standard Webhooks](https://github.com/standard-webhooks/standard-webhooks/blob/3d65b1824b6697f05a5a4584e7062bd23512fc8e/spec/standard-webhooks.md): HMAC-SHA256 with a secret that the producer and the consumer share. This section states what a RESO implementation needs; where it is silent, Standard Webhooks applies.

**The secret.** The producer creates a signing secret when a subscription first has a `CallbackUrl`, whether at creation or in a later update.

* The secret MUST be between 24 and 64 random bytes, from a cryptographically secure random number generator, and MUST be unique to the subscription.
* It is serialized as its base64 encoding prefixed with `whsec_`, for example `whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw`.
* The producer MUST return the secret in `SigningSecret` in the response to the request that created it, and MUST return null for `SigningSecret` in every other response. A consumer that did not keep the secret asks for a new one.
* A subscription without a `CallbackUrl` has no secret. When an update removes the `CallbackUrl`, the producer discards the secret.

**The headers.** A producer MUST send these three headers with every delivery:

| Header | Value |
| :--- | :--- |
| `webhook-id` | The identifier of the message. It MUST be unique among the messages of the subscription, MUST stay the same each time the message is sent again and MUST NOT contain a full stop (`.`). It has meaning only within its subscription, where it lets the consumer recognize a message that is sent again; it is not resolved against anything. |
| `webhook-timestamp` | The time of this delivery attempt, as an integer Unix timestamp in seconds. It changes each time the message is sent again. |
| `webhook-signature` | One or more signatures, separated by spaces. |

**The signature.** The signed content is the `webhook-id`, the `webhook-timestamp` and the body of the request, joined by full stops:

```
signature = base64(HMAC-SHA256(key = secret, message = webhook-id + "." + webhook-timestamp + "." + body))
```

where `secret` is the bytes obtained by base64-decoding the part of the serialized secret after `whsec_`, and `body` is the bytes of the request body exactly as sent. Each signature in the header is the identifier `v1`, a comma and the base64 signature: `v1,fmfrMBUoQVzNeI2BU4apxpp+T9lgnODooj4ntDUJ+s4=`. Because the timestamp is signed, the signature changes each time a message is sent again.

A producer MAY add signatures of other schemes Standard Webhooks defines to the header, each with its own identifier. Under this endorsement a consumer verifies against the `v1` signatures and passes over the others.

**Verifying.** Standard Webhooks describes these steps as guidance. Under this endorsement they are requirements, because a signature that is not verified protects nothing. A consumer that receives deliveries under this endorsement:

* MUST compute the signature over the raw bytes of the body it received, before parsing them, and MUST accept the delivery only when the result equals one of the `v1` signatures in the header. Standard Webhooks notes that parsing the body as JSON and serializing it again is a common cause of failed verification.
* MUST reject a delivery whose `webhook-timestamp` differs from its own clock by more than its tolerance, to prevent an old delivery from being sent again. Standard Webhooks leaves the tolerance to the consumer. A consumer SHOULD use five minutes, the value in the Standard Webhooks JavaScript library.
* MUST answer a delivery it rejects with a status code that is not `2xx`, and does not process its events.
* SHOULD compare signatures with a constant-time comparison, and SHOULD use `webhook-id` to recognize a message it has already processed.

**Replacing the secret.** The consumer asks for a new secret by updating `SigningSecret` to null. This is the only value a consumer can send for `SigningSecret`.

* The producer MUST create a new secret and return it in `SigningSecret` in the response to that request.
* For an overlap period after the replacement, the producer MUST sign every delivery with both the new secret and the one it replaced, and send both signatures in `webhook-signature`, so no delivery fails while the consumer deploys the new secret. The length of the overlap period is the producer's to set and to document. After it, the producer discards the old secret.

**REQUEST**
```
PATCH https://api.reso.org/EntityEventSubscription('12345')
  OData-Version: 4.01
  Content-Type: application/json
  Accept: application/json
  Prefer: return=representation
```
```json
{
  "SigningSecret": null
}
```

The response is the representation of the subscription with `"SigningSecret": "whsec_AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8="`. A delivery during the overlap period carries two signatures, the first made with the new secret and the second with the old:

```
POST https://my.api.com/feeds
  Content-Type: application/json
  EntityEventSource: OpenHouse Canceled
  webhook-id: msg_12345_117
  webhook-timestamp: 1796400000
  webhook-signature: v1,yvOffiM+PIONcxEw+bDNa0pyzRQx7yHj3j7sK+N6890= v1,AqrQV9aOmCp4frgAIzNB9tlLQxEGBx6fPLpsh0c0Aho=
```
```json
{"@reso.context":"urn:reso:metadata:2.0:resource:entityevent","EntityEventSequence":117,"ResourceName":"OpenHouse","ResourceRecordKey":"2001","EventTypes":["Canceled"]}
```

## Section 2.10: Credentials for the Callback

A signature tells the consumer that a delivery came from the producer and was not altered. It is not authorization. A consumer MAY also require the producer to present credentials, for example an OAuth2 bearer token in the `Authorization` header as the examples of RCP-28 show.

Credentials are never sent to the EntityEventSubscription Resource, and `CallbackCredentialId` is an identifier, never the credential itself. The consumer establishes them with the producer through a secure process outside this specification, the producer gives them an identifier and the subscription refers to them by that identifier in `CallbackCredentialId`.

* When `CallbackCredentialId` is not null, the producer MUST present those credentials in the `Authorization` header of every delivery of the subscription.
* A producer MUST refuse, with `400 Bad Request` and `target` `CallbackCredentialId`, a create or update request whose `CallbackCredentialId` does not identify credentials the client established with it.

`CallbackCredentialId` is resolved only by the producer that issued it, against the credentials that client established there; it has no meaning to any other system.

**Not decided.** RCP-28 requires the consumer to establish authorization with the producer using a bearer token, and this endorsement depends on RCP-28. Whether a delivery under this endorsement needs that token as well as its signature, or the signature is enough, is not decided ([Open Questions](#open-questions)), and neither is how credentials are established or which kinds a producer supports. `CallbackCredentialId` is nullable in this draft so that either answer can be written in without changing the resource; the draft does not say that a subscription without credentials conforms.

## Section 2.11: Endpoint Verification

A producer that sends requests to URLs its clients choose has to protect itself and others: from URLs that point into its own network, and from URLs whose operator never asked for the requests.

**Acceptable addresses.**

* `CallbackUrl` MUST be an absolute URL with the `https` scheme.
* A producer MUST refuse a `CallbackUrl` whose host is, or resolves to, an address that is not globally reachable: any IPv4 or IPv6 address in a block that the IANA Special-Purpose Address Registries list with Globally Reachable false. Those blocks include loopback (`127.0.0.0/8`, `::1/128`), private-use (`10.0.0.0/8`, `172.16.0.0/12`, `192.168.0.0/16`), link-local (`169.254.0.0/16`, `fe80::/10`), shared address space (`100.64.0.0/10`) and unique-local (`fc00::/7`).
* The producer MUST make the same check on the address it connects to for every delivery and every verification request, because the address a name resolves to can change after the subscription is created. A delivery to an address that fails the check is a failed delivery.
* A producer MUST NOT follow redirects. A `3xx` response is a failed delivery.

**The endpoint agrees.** Before the first delivery to a `CallbackUrl`, the producer confirms that the endpoint is operated by someone who holds the subscription's signing secret. The check is the endpoint verification extension of Standard Webhooks, which is optional there and is a requirement of this endorsement ([Open Questions](#open-questions)).

1. When the consumer starts a subscription whose `CallbackUrl` has not passed verification since it was last set, the producer sends a `POST` request to the `CallbackUrl` with a `webhook-challenge` header: 32 random bytes, base64 encoded, new for every request. The request is signed as Section 2.9 defines. Standard Webhooks does not dictate the body of this request; under this endorsement it is a batch with no events.
2. The consumer answers with a `2xx` status code and a `webhook-challenge-response` header, computed from the challenge exactly as received:

```
verification_key = HMAC-SHA256(key = secret, message = "wev-v1")
webhook-challenge-response = "v1," + base64(HMAC-SHA256(key = verification_key, message = challenge))
```

3. The producer accepts the update that starts the subscription only when the response has a `2xx` status code and the header equals the value it computes with the subscription's current secret, or with the one it replaced during an overlap period. In every other case, including a timeout or a redirect, the producer MUST refuse the update that asked to start the subscription.

A producer MUST NOT deliver events to a `CallbackUrl` that has not passed this verification. When an update sets `CallbackUrl` to a URL, for the first time or in place of another, the producer MUST stop the subscription, and the new URL is verified when the consumer starts it again.

A request that carries `webhook-challenge` is not a delivery. A consumer MUST answer it with the `webhook-challenge-response` header, and a producer MUST NOT send `webhook-challenge` in a request that delivers events.

**REQUEST**
```
POST https://my.api.com/feeds
  Content-Type: application/json
  webhook-id: msg_12345_verify_1
  webhook-timestamp: 1796313000
  webhook-signature: v1,7cuEND4FBo2V9ZXhZ7PwkX3yhgEMpfGjB8m6O+6JERU=
  webhook-challenge: 0njH7N3kV5eXPB+/eh+eoA2Ahvz2JgNp0iC/BLOl6yM=
```
```json
{"@reso.context":"urn:reso:metadata:2.0:resource:entityevent","value":[]}
```

**RESPONSE**
```
HTTP/2 204
  webhook-challenge-response: v1,2WoO4Z1kjgoudcvk4PX/8LDD6FNJDEUHMtYqZpNx/FA=
```

## Section 2.12: Failed Deliveries and Retries

The Polite Behavior of RCP-28 applies to every subscription. RCP-28 leaves most of it to the producer's judgment, and Standard Webhooks gives its delivery guidance as recommendations. The requirements below are this endorsement's own. They apply to the subscriptions it defines, so that their behavior can be tested, and they change nothing for a producer that pushes under RCP-28 alone.

* **Retry.** When a delivery fails, the producer MUST send the same message again, with the same `webhook-id`, a new `webhook-timestamp` and a new signature. A producer SHOULD increase the delay between attempts, for example exponentially, and SHOULD add random variation to it.
* **Retry-After.** When a response carries a `Retry-After` header, the producer MUST NOT send to that subscription again before the time it gives.
* **Too fast.** After a `429`, `502` or `504` response, a producer SHOULD slow its deliveries to that subscription.
* **Time allowed.** A producer SHOULD allow a consumer between 15 and 30 seconds to answer a delivery before it treats the delivery as failed.
* **Gone.** When a delivery is answered with `410 Gone`, the producer MUST stop the subscription.
* **Giving up.** The number of attempts and the time over which they are made are the producer's to set and to document. When they are used up, the producer MUST stop the subscription, leaving its `EntityEventSequence` at the last event that was delivered successfully.

A subscription the producer stops loses nothing. Its position stays where delivery last succeeded, the events remain in the EntityEvent Resource and delivery continues from the position when the consumer starts the subscription again. A producer MAY keep the messages it could not deliver, for example in a dead-letter queue, for diagnosis; a correct result never depends on them.

A consumer learns that the producer stopped a subscription by reading it: `ActiveYN` is `false`. A producer SHOULD also tell the consumer through another channel, such as email, as Standard Webhooks advises when delivery fails consistently.

<br /><br />

# Section 3: Certification

This endorsement has two roles. The producer checks apply to a system that hosts the EntityEventSubscription Resource. The consumer checks apply to a system that receives deliveries; whether the consumer role is certified as its own endorsement is an [open question](#open-questions). Add/Edit behavior is tested with the testing rules of RCP-10, applied to the EntityEventSubscription Resource, and the checks below are in addition to them.

Because the tests create and change subscriptions, they are not required to run on a production server, as with RCP-10.

RESO will validate the following for a **producer**.

**EventTypes** – these checks apply only when the metadata declares `EventTypes` on the EntityEvent Resource. The field, its lookup and its values are Data Dictionary elements; the checks here cover what Sections 2.2 and 2.3 add.

* `EventTypes` is declared as a multi-valued enumeration in one of the Web API Core forms for String List, Multi.
* In a sample of EntityEvent records, `EventTypes` is always a JSON array and never null.
* For a sample of records, requesting the same `EntityEventSequence` again returns the same `EventTypes`.
* A request with `$filter=EventTypes/any(EventType: EventType eq '<value>')`, where the value is taken from the sample, succeeds, and every record returned has that value in `EventTypes`. The same holds when the filter is joined by `and` to a comparison on `EntityEventSequence` and to `ResourceName eq '<name>'`.

**The Resource**

* The producer provides the EntityEvent Resource, which is tested with the testing rules of RCP-27.
* The metadata declares `EntityEventSubscription` with the fields of Section 2.4, in the types shown there, and the `EntityEvents` navigation property.
* A subscription created with one set of credentials is answered with `404 Not Found` when read, updated or deleted with a second set of credentials that the applicant supplies for a different client.

**Create, Update and Delete**

* A subscription created without `EntityEventSequence` is returned with an `EntityEventSequence` that is not less than that of the most recent event the EntityEvent Resource returned to the same client immediately before the request, and no event from before the request is returned or delivered through it.
* A subscription created without a `CallbackUrl` and without `ActiveYN` is returned with `ActiveYN` `true`. One created with a `CallbackUrl` is returned with `ActiveYN` `false`, and a create request with a `CallbackUrl` and `ActiveYN` `true` is refused.
* A create request with a `CallbackUrl` returns the representation with a `SigningSecret`, including when the request asks for `return=minimal`.
* Create and update requests with each of the following are answered with `400 Bad Request` and an RCP-10 error response whose `details` names the field, and a read afterward shows that nothing changed: an `EntityEventFilter` that is not a valid filter; an `EntityEventFilter` that refers to `EntityEventSequence`; a `SigningSecret` that is not null; a `CallbackCredentialId` that identifies nothing.
* `ResourceName eq '<name>'` is accepted in `EntityEventFilter`. When the producer serves `EventTypes`, so are the `any` expression of Section 2.3 and the two joined by `and`.
* After a subscription is deleted, a read of it is answered with `404 Not Found` and the test endpoint receives no further delivery for it.

**Start, Stop and Pull**

* A `GET` of `EntityEvents` for a started subscription, with or without a `CallbackUrl`, returns EntityEvent records, each of which matches the subscription's filter and has an `EntityEventSequence` greater than the subscription's, in ascending order. Each record is also returned by the EntityEvent Resource to the same client.
* The same request made twice, with no update between, returns the same first record, and the subscription's `EntityEventSequence` is unchanged.
* After `EntityEventSequence` is updated to the sequence of a returned record, the next request returns only later records. After it is updated to a value that is no event's sequence, the next request begins with the first later event.
* After `ActiveYN` is updated to `false`, a `GET` of `EntityEvents` is answered with a `4XX` status code and the test endpoint receives no delivery. A read of the subscription shows its filter and position unchanged. After `ActiveYN` is updated to `true`, events after the position are returned or delivered.

**Push** – RESO operates a test endpoint that the producer delivers to.

* Every delivery is a `POST` whose body is valid RESO Common Format for the EntityEvent Resource, single or batch, and contains no field that is not declared on the producer's EntityEvent Resource.
* The events arrive in ascending order of `EntityEventSequence`. While the test endpoint answers a message with a failure, no message with later events arrives.
* After the test endpoint answers a delivery with `200`, a read of the subscription shows `EntityEventSequence` equal to the highest sequence in that message.
* Each event delivered is also returned by the EntityEvent Resource to the subscription's owner.
* When the subscription has an `EntityEventSource`, every delivery carries it in the `EntityEventSource` header. When it has a `CallbackCredentialId`, every delivery carries the `Authorization` header.

**Signing**

* The `SigningSecret` returned at creation begins with `whsec_`, the remainder decodes from base64 to between 24 and 64 bytes and two subscriptions receive different secrets.
* Every read of the subscription, and every update response that does not replace the secret, returns null for `SigningSecret`.
* Every delivery carries `webhook-id`, `webhook-timestamp` and `webhook-signature`. `webhook-timestamp` is an integer within the tolerance of the time the delivery was received. `webhook-id` contains no full stop and differs between two different messages. A `v1` signature in the header equals the signature RESO computes from the secret, the two headers and the raw body.
* When the test endpoint fails a delivery, the next delivery of that message has the same `webhook-id` and body, a later or equal `webhook-timestamp` and a signature that verifies.
* After `SigningSecret` is updated to null, the response carries a new secret that differs from the first, and the next delivery carries two `v1` signatures, one that verifies with each secret.

**Endpoint Verification**

* Create and update requests with each of the following in `CallbackUrl` are answered with `400 Bad Request`: a URL with the `http` scheme; a URL whose host is a loopback, private-use or link-local address literal; a URL whose host name resolves to such an address.
* Before any delivery of events, the test endpoint receives a signed `POST` with a `webhook-challenge` header and no events. When the test endpoint answers with the correct `webhook-challenge-response`, the update that starts the subscription succeeds.
* When the test endpoint answers the challenge with a wrong value, with no header, with a redirect or with a failure, the update is refused, the subscription stays stopped and no events are delivered.
* After `CallbackUrl` is updated, the subscription is returned with `ActiveYN` `false`, and a new challenge precedes any delivery to the new URL.
* No request that carries `webhook-challenge` carries events.
* When the test endpoint answers a delivery with a redirect to a second URL, the second URL receives nothing and the message is sent again to the `CallbackUrl`.
* When the address of the test endpoint's host name changes to one that is not globally reachable after the subscription is started, deliveries fail and the subscription is stopped as Section 2.12 describes.

**Failed Deliveries**

* When the test endpoint answers with `429` and `Retry-After: 60`, no further delivery for that subscription arrives for 60 seconds.
* When the test endpoint answers with `410`, a read of the subscription shows `ActiveYN` `false`, and no further delivery arrives until the consumer starts the subscription, including after the test endpoint answers normally again.
* A subscription that the consumer stopped, or that the producer stopped, is never returned with `ActiveYN` `true` until an update from its owner sets it.
* When the test endpoint fails every delivery, the subscription is stopped within the limits the applicant documents, and its `EntityEventSequence` is the highest sequence of the last message that succeeded. After the test endpoint recovers and `ActiveYN` is updated to `true`, the events after that position are delivered.

RESO will validate the following for a **consumer**. RESO operates a producer, the consumer creates a subscription on it for an endpoint the consumer operates and the consumer starts the subscription.

* The endpoint answers a request with a `webhook-challenge` header with a `2xx` status code and the correct `webhook-challenge-response`.
* The endpoint answers a correctly signed delivery with a `2xx` status code.
* The endpoint answers with a status code that is not `2xx`: a delivery whose body was changed after signing; a delivery signed with a different secret; a delivery with no `webhook-signature`; and a correctly signed delivery whose `webhook-timestamp` is one hour old.
* The endpoint answers with a `2xx` status code a delivery that carries two `v1` signatures of which only the second is correct.

<br /><br />

# Section 4: Contributors

This document was written by [Joshua Darnell](mailto:josh@reso.org).

It is based on the discussion at the Summer 2023 Developers Workshop and on the contributions to [Discussion #91](https://github.com/RESOStandards/transport/discussions/91), [Discussion #144](https://github.com/RESOStandards/transport/discussions/144) and [Issue #142](https://github.com/RESOStandards/transport/issues/142). Thanks to the Transport and Certification volunteers who contributed to this proposal.

<br /><br />

# Section 5: References

Please see the following references for more information regarding topics covered in this document:

* [RCP-27: RESO EntityEvent Resource and Replication Model](./entity-events.md)
* [RCP-28: Push Replication Using Webhooks and the RESO EntityEvent Resource](./webhooks.md)
* [RCP-10: RESO Web API Add/Edit Endorsement](./web-api-add-edit.md)
* [RCP-25: RESO Common Format](./reso-common-format.md)
* [RESO Web API Core](./web-api-core.md) – the data type mappings and the lambda operators
* [RESO Data Dictionary 2.1 reference metadata](https://github.com/RESOStandards/transport/tree/main/references/dd) – the EntityEvent Resource and the `EventType` lookup of the InternetTracking Resource
* [Standard Webhooks 1.0.0](https://github.com/standard-webhooks/standard-webhooks/blob/3d65b1824b6697f05a5a4584e7062bd23512fc8e/spec/standard-webhooks.md) – the signature scheme, the headers, secret rotation and delivery guidance
* [Standard Webhooks](https://www.standardwebhooks.com/) – the project's website, and its [JavaScript library](https://github.com/standard-webhooks/standard-webhooks/blob/3d65b1824b6697f05a5a4584e7062bd23512fc8e/libraries/javascript/src/index.ts), the source of the five-minute tolerance
* [Standard Webhooks: Webhook Endpoint Verification](https://github.com/standard-webhooks/standard-webhooks/blob/3d65b1824b6697f05a5a4584e7062bd23512fc8e/spec/extensions/endpoint-verification.md) – the challenge and its response
* [OData 4.01 Part 1: Protocol](https://docs.oasis-open.org/odata/odata/v4.01/odata-v4.01-part1-protocol.html) – Section 8.2.4, `If-Match`; Section 8.2.8.7, the `return` preference; Section 11.2.7, Requesting Related Entities; Section 11.4, Data Modification
* [OData 4.01 Part 2: URL Conventions](https://docs.oasis-open.org/odata/odata/v4.01/odata-v4.01-part2-url-conventions.html) – Section 5.1.1.13.1, the `any` operator
* [OData 4.01 Common Schema Definition Language (CSDL) XML](https://docs.oasis-open.org/odata/odata-csdl-xml/v4.01/odata-csdl-xml-v4.01.html) – Section 7.2.1, Nullable
* [RFC 2104: HMAC: Keyed-Hashing for Message Authentication](https://www.rfc-editor.org/rfc/rfc2104)
* [RFC 6890: Special-Purpose IP Address Registries](https://www.rfc-editor.org/rfc/rfc6890), with the [IANA IPv4](https://www.iana.org/assignments/iana-ipv4-special-registry/) and [IPv6](https://www.iana.org/assignments/iana-ipv6-special-registry/) registries and their Globally Reachable column
* [RFC 9110: HTTP Semantics](https://www.rfc-editor.org/rfc/rfc9110) – `Retry-After`, `409 Conflict` and `410 Gone`
* [RFC 6585: Additional HTTP Status Codes](https://www.rfc-editor.org/rfc/rfc6585) – `429 Too Many Requests`
* [RFC 2119: Key words for use in RFCs to Indicate Requirement Levels](https://www.rfc-editor.org/rfc/rfc2119)
* [Transport Discussion #91](https://github.com/RESOStandards/transport/discussions/91), [Discussion #144](https://github.com/RESOStandards/transport/discussions/144) and [Issue #142](https://github.com/RESOStandards/transport/issues/142)

<br /><br />

# Section 6: Appendices

## Proposed Data Dictionary Elements

The elements this proposal defines are in [Section 2.4](#section-24-entityeventsubscription-resource): the EntityEventSubscription Resource with its fields and its `EntityEvents` expansion. Nothing is deprecated.

None of these elements is in a published version of the Data Dictionary. Adding them, with their names and definitions, is a request to the Data Dictionary Workgroup, and this proposal depends on that group's decision. The definitions in Section 2.4 are offered as a starting point.

The `EventTypes` field and the `EntityEventTypes` lookup are not among them. They are Data Dictionary elements already ([Section 2.2](#section-22-eventtypes-in-the-entityevent-resource)).

## Design Rationale

**Deliver the event, never the record.** The original EntityEvent proposal avoided putting anything in the log that could expose information about an event, and the Developers Workshop approved event types but not payloads. A delivery therefore says that a record changed and where to read it. The consumer reads the record with its own authorization, so a producer has one place where access is decided, and a delivery that reaches the wrong hands gives away keys and not data.

**An existing signature specification.** Discussion #144 lists four large webhook providers, each of which signs requests with a header of its own: `Stripe-Signature`, `X-Hub-Signature`, `X-Slack-Signature` and `X-Shopify-Hmac-SHA256`. A consumer implements each one separately. Standard Webhooks defines one scheme, with the timestamp and message identifier inside the signature so an old request can be recognized, and it has libraries in nine languages. Adopting it leaves RESO nothing cryptographic to maintain. This proposal requires only the symmetric scheme, which needs no key distribution beyond the secret the subscription already returns.

**The producer creates the secret.** A secret the consumer chooses can be weak or reused. A secret the producer creates is random, unique to the subscription and seen once.

**Add/Edit, and no new protocol.** A subscription is a record, so it is managed with the actions RESO already certifies. Starting, stopping and replacing the secret are updates to fields for the same reason: no OData action or function is introduced.

**A stopped subscription delivers nothing.** `ActiveYN` has one meaning for both ways of receiving events. A consumer of a stopped subscription can still read the EntityEvent Resource itself.

**The log is the record of what happened.** A push is a prompt to read. Retries end, endpoints go away and queues are emptied, so nothing in this proposal depends on a delivery being kept. The position of the subscription and the EntityEvent Resource are enough to continue, by push or by pull, from the last event that was received.

**Strict order.** Sending a later message before an earlier one has succeeded would let the position pass an event the consumer never received. Holding back one subscription costs only that subscription.

## Worked Example

A consumer wants to hear about canceled open houses at its own endpoint.

1. **Create.** The consumer creates a subscription with a filter, a position of 103, a `CallbackUrl` and a label. The producer returns it with `"ActiveYN": false` and `"SigningSecret": "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"` (the request and response of [Section 2.5](#section-25-creating-updating-and-deleting-subscriptions)). The consumer stores the secret with its endpoint.
2. **Start.** The consumer updates `ActiveYN` to `true` ([Section 2.6](#section-26-starting-and-stopping-a-subscription)). Before answering, the producer sends the challenge of [Section 2.11](#section-211-endpoint-verification) to `https://my.api.com/feeds`. The endpoint computes `verification_key` from its secret, which is `w0AwXgXeZ+n5Kvmq/fCsdKc0JgeFSZVI7D05gJOAyTY=` in base64, and answers with `webhook-challenge-response: v1,2WoO4Z1kjgoudcvk4PX/8LDD6FNJDEUHMtYqZpNx/FA=`. The producer answers the update with `"ActiveYN": true`.
3. **Deliver.** Events 104 and 110 match the filter. The producer sends them in one message, `msg_12345_104_110`, at `1796313600` ([Section 2.8](#section-28-pushing-events-through-a-subscription)). The signed content is `msg_12345_104_110.1796313600.` followed by the body, and the signature is `v1,fmfrMBUoQVzNeI2BU4apxpp+T9lgnODooj4ntDUJ+s4=`. The endpoint verifies it, answers `200` and queues the two events. The producer sets the subscription's `EntityEventSequence` to 110.
4. **Read the records.** For each event, the consumer requests the record from the producer with its own token, for example `GET https://api.reso.org/OpenHouse('539')`.
5. **A failure.** Had the endpoint answered `503` with `Retry-After: 60`, the producer would have waited at least 60 seconds and sent the same message again with the same `webhook-id`, `webhook-timestamp: 1796313660` and the signature `v1,yn5tDL7PK3hds/tshI4Q/08CL7NNOKqZr6R27BUiYHo=`.
6. **Replace the secret.** The consumer updates `SigningSecret` to null and receives a new secret. The next delivery carries two signatures ([Section 2.9](#section-29-signing-deliveries)).
7. **Stop and remove.** The consumer updates `ActiveYN` to `false`. A read of the subscription shows:

```json
{
  "@odata.context": "https://api.reso.org/$metadata#EntityEventSubscription/$entity",
  "@odata.id": "https://api.reso.org/EntityEventSubscription('12345')",
  "@odata.editLink": "https://api.reso.org/EntityEventSubscription('12345')",
  "@odata.etag": "W/\"DEFxOC0wMS0yM1QwODo1Njo0NS4yMi0wODowMA==\"",
  "EntityEventSubscriptionKey": "12345",
  "EntityEventFilter": "ResourceName eq 'OpenHouse' and EventTypes/any(EventType: EventType eq 'Canceled')",
  "EntityEventSequence": 117,
  "CallbackUrl": "https://my.api.com/feeds",
  "CallbackCredentialId": null,
  "EntityEventSource": "OpenHouse Canceled",
  "ActiveYN": false,
  "SigningSecret": null,
  "ModificationTimestamp": "2026-12-04T16:05:00Z"
}
```

Later the consumer removes it:

**REQUEST**
```
DELETE https://api.reso.org/EntityEventSubscription('12345')
  OData-Version: 4.01
  If-Match: W/"DEFxOC0wMS0yM1QwODo1Njo0NS4yMi0wODowMA=="
```

**RESPONSE**
```
HTTP/2 204 No Content
  OData-Version: 4.01
```

A second consumer wants the same events without hosting an endpoint. It creates subscription `67890` with the same filter, a position of 103 and no `CallbackUrl`, and the producer returns it started. The consumer reads it when it chooses:

**REQUEST**
```
GET https://api.reso.org/EntityEventSubscription('67890')/EntityEvents
  OData-Version: 4.01
  Accept: application/json
```

**RESPONSE**
```
HTTP/2 200 OK
  OData-Version: 4.01
  Content-Type: application/json
```
```json
{
  "@odata.context": "https://api.reso.org/$metadata#EntityEvent",
  "value": [
    {
      "EntityEventSequence": 104,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "539",
      "ResourceRecordUrl": "https://api.reso.org/OpenHouse('539')",
      "EventTypes": ["Canceled"]
    },
    {
      "EntityEventSequence": 110,
      "ResourceName": "OpenHouse",
      "ResourceRecordKey": "1239",
      "ResourceRecordUrl": "https://api.reso.org/OpenHouse('1239')",
      "EventTypes": ["Canceled"]
    }
  ]
}
```

It then updates `EntityEventSequence` to 110, and the next read returns only later events ([Section 2.7](#section-27-pulling-events-through-a-subscription)).

A third consumer has established credentials with the producer, which identified them as `credentials1234`. Its create request names them:

```json
{
  "EntityEventFilter": "EventTypes/any(EventType: EventType eq 'Delete Fraud')",
  "CallbackUrl": "https://my.api.com/fraud",
  "CallbackCredentialId": "credentials1234"
}
```

The producer returns the subscription with `"CallbackCredentialId": "credentials1234"`, and each of its deliveries carries the header `Authorization: Bearer <token>` with the signature headers.

The signatures in this document were computed with the secrets shown, by the formula of Section 2.9. The first secret, the challenge, the verification key and the challenge response are the examples published in the Standard Webhooks endpoint verification extension.

## Open Questions

These are decisions the Workgroup has not made. The draft states one answer for each so that it can be implemented and tested, and each can change.

1. **Credentials for the callback.** `CallbackCredentialId` is carried from the original proposal, which asked whether credentials belong in the subscription or are added in another process and referred to by an identifier. Discussion #144 assumed a secure process outside the subscription. That process is not specified here. RCP-28 requires the consumer to establish authorization with a bearer token. Does a delivery under this endorsement need that token as well as its signature, or is the signature enough, and if it is enough, does RCP-28 change to match in its next major version? Section 2.10 leaves this undecided.
2. **What event type values reveal.** The original proposal said RESO would provide a few well-known values that do not reveal information about the record, for example a status change and not a closed listing. The values of `EntityEventTypes` say more than that. Whether this document needs to say anything about it is a question for the Workgroup; the values themselves are the Data Dictionary's.
3. **Who keeps the position.** The original proposal assumed the consumer remembers where it is in the feed and left the alternative for discussion. This draft has the producer move the position as pushes succeed, because starting, stopping and retrying need a position on the producer, and has the consumer move it for pulls.
4. **Whether the position is inclusive.** This draft follows the field's definition in the original proposal, the last sequence the client received, so delivery continues with later events. A note in the same proposal describes resuming with the first event greater than or equal to the value sent.
5. **How a secret is replaced.** Updating `SigningSecret` to null keeps secret replacement inside Add/Edit. An OData action is the alternative. The length of the overlap period is left to the producer; should the specification set a minimum?
6. **Whether endpoint verification is a MUST or a SHOULD.** The Standard Webhooks extension it uses was added to that specification on October 30, 2026, and extensions are optional there. This draft makes it a MUST, so that nothing is sent to an endpoint whose operator has not agreed to receive it.
7. **The consumer label.** Discussion #91 said more research was needed on how a consumer tells feeds apart. This draft adds `EntityEventSource` to the subscription and sends it in the RCP-28 header of the same name.
8. **Pull.** The `EntityEvents` navigation property is one way to read a subscription. The alternatives are a bound function, or leaving the consumer to build the query on the EntityEvent Resource from the saved filter and position.
9. **Retry attributes.** The original proposal asked whether retry and dead-letter attributes are communicated in the subscription. This draft leaves them to the producer's documentation and adds no fields for them.
10. **The timestamp tolerance.** Standard Webhooks leaves it to the consumer. Should RESO fix it at five minutes?
11. **Certifying consumers.** Section 3 lists consumer checks. Whether they form a separate endorsement, and what it is called, is not decided.
12. **Authors.** RCP-27 and RCP-28, which this proposal extends, list a second author. The author list of this proposal is to be confirmed.

<br /><br />

# Section 7: License
This document is covered by the [RESO EULA](https://www.reso.org/eula/).

Please [contact RESO](mailto:info@reso.org) if you have any questions.
