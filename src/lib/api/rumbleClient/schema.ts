// This file is auto-generated. Do not edit manually.
// @generated
/* eslint-disable */
// biome-ignore-all lint: This file is auto-generated
// biome-ignore-all assist: This file is auto-generated
// biome-ignore-all syntax: This file is auto-generated
import type { IntrospectionQuery } from "graphql";
export const schema = {
  "__schema": {
    "queryType": {
      "name": "Query",
      "kind": "OBJECT"
    },
    "mutationType": {
      "name": "Mutation",
      "kind": "OBJECT"
    },
    "subscriptionType": {
      "name": "Subscription",
      "kind": "OBJECT"
    },
    "types": [
      {
        "kind": "OBJECT",
        "name": "Address",
        "fields": [
          {
            "name": "countryCode",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "locality",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "postalCode",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "region",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "streetAddress",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "AddressInput",
        "inputFields": [
          {
            "name": "countryCode",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            }
          },
          {
            "name": "locality",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "postalCode",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "region",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "streetAddress",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "BigInt"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "BigIntWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "BigIntWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BigIntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "BigIntWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "BigInt",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "BigInt",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "BigInt",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "BigInt",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "BigInt",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "BigInt",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "BigInt",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "BigInt",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "Boolean"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "BooleanWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "BooleanWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "BooleanWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Boolean",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Boolean",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Boolean",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Boolean",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Boolean",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "Bytes"
      },
      {
        "kind": "SCALAR",
        "name": "Date"
      },
      {
        "kind": "SCALAR",
        "name": "DateTime"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "DateTimeWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTimeWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateTimeWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTimeWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTime",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTime",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTime",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTime",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateTime",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "DateWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "DateWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Date",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Date",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Date",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            }
          },
          {
            "name": "ilike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Date",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "like",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            }
          },
          {
            "name": "notIlike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Date",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "notLike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Editions",
        "fields": [
          {
            "name": "events",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Events",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "people",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "People",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "project",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "ProjectEnum",
                "kind": "ENUM",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "roleAssignments",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Roleassignments",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "RoleassignmentsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "RoleassignmentsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "year",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "EditionsOrderInputArgument",
        "inputFields": [
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "project",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "year",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "EditionsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "EditionsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EditionsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "EditionsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "events",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "people",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PeopleWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "project",
            "type": {
              "kind": "ENUM",
              "name": "ProjectEnum",
              "ofType": null
            }
          },
          {
            "name": "roleAssignments",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "RoleassignmentsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "year",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "EmailAddress"
      },
      {
        "kind": "ENUM",
        "name": "EventkindEnum",
        "enumValues": [
          {
            "name": "epl"
          },
          {
            "name": "konferenz"
          },
          {
            "name": "vbt"
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Events",
        "fields": [
          {
            "name": "days",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduledays",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduledaysOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduledaysWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "drinksClosedAt",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "edition",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Editions",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "editionId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "groups",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Groups",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "items",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleitems",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "kind",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "EventkindEnum",
                "kind": "ENUM",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "locations",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Locations",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "mutedWarnings",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Mutedwarnings",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "MutedwarningsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "MutedwarningsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "name",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "project",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "shuttleAlertChannel",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "shuttleLateMinutes",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "shuttleSlack",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "ShuttleslackEnum",
                "kind": "ENUM",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "shuttleSlackLead",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "vehicles",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Vehicles",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "VehiclesOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "VehiclesWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "year",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "EventsOrderInputArgument",
        "inputFields": [
          {
            "name": "drinksClosedAt",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "editionId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "kind",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "shuttleAlertChannel",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "shuttleLateMinutes",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "shuttleSlack",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "shuttleSlackLead",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "EventsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "EventsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "EventsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "days",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduledaysWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "drinksClosedAt",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateTimeWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "edition",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EditionsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "editionId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "groups",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "GroupsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "items",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "kind",
            "type": {
              "kind": "ENUM",
              "name": "EventkindEnum",
              "ofType": null
            }
          },
          {
            "name": "locations",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "mutedWarnings",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "MutedwarningsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "shuttleAlertChannel",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "shuttleLateMinutes",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "shuttleSlack",
            "type": {
              "kind": "ENUM",
              "name": "ShuttleslackEnum",
              "ofType": null
            }
          },
          {
            "name": "shuttleSlackLead",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "vehicles",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "VehiclesWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "Float"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "FloatWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "FloatWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "FloatWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "FloatWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Float",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Float",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Float",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            }
          },
          {
            "name": "ilike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Float",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "like",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            }
          },
          {
            "name": "notIlike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Float",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "notLike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "GeocodeResult",
        "fields": [
          {
            "name": "lat",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Float",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "lng",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Float",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "name",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "OBJECT",
        "name": "Groupmembers",
        "fields": [
          {
            "name": "group",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Groups",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "groupId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "person",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "People",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "personId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "GroupmembersOrderInputArgument",
        "inputFields": [
          {
            "name": "groupId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "GroupmembersWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "GroupmembersWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "GroupmembersWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "GroupmembersWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "group",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "GroupsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "groupId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "person",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PeopleWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Groups",
        "fields": [
          {
            "name": "event",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "eventId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "members",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Groupmembers",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupmembersOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupmembersWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "name",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "scope",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "ScopeEnum",
                "kind": "ENUM",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "GroupsOrderInputArgument",
        "inputFields": [
          {
            "name": "eventId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "scope",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "GroupsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "GroupsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "GroupsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "GroupsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "event",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "members",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "GroupmembersWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "scope",
            "type": {
              "kind": "ENUM",
              "name": "ScopeEnum",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "ID"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "IDWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "IDWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IDWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "IDWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ID",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ID",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ID",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            }
          },
          {
            "name": "ilike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ID",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "like",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            }
          },
          {
            "name": "notIlike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ID",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "notLike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "Int"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "IntWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "IntWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "IntWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Int",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Int",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Int",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "ilike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Int",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "like",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "notIlike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "Int",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "notLike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ItemPerson",
        "inputFields": [
          {
            "name": "driver",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            }
          },
          {
            "name": "responsible",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "JSON"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "JSONWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSONWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "JSONWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSONWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSON",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSON",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSON",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "JSON",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSON",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "JSON",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "JSON",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "Locale"
      },
      {
        "kind": "OBJECT",
        "name": "Locations",
        "fields": [
          {
            "name": "address",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "children",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Locations",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "dayStarts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Persondaystarts",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PersondaystartsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PersondaystartsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "event",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "eventId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "items",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleitems",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "lat",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "lng",
            "type": {
              "kind": "SCALAR",
              "name": "Float",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "name",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "parent",
            "type": {
              "kind": "OBJECT",
              "name": "Locations",
              "ofType": null
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "parentId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "scope",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "ScopeEnum",
                "kind": "ENUM",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "shuttlesFrom",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleitems",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "LocationsOrderInputArgument",
        "inputFields": [
          {
            "name": "address",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "lat",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "lng",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "parentId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "scope",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "LocationsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "LocationsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "LocationsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "address",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "children",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "dayStarts",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PersondaystartsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "event",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "items",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "lat",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "FloatWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "lng",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "FloatWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "parent",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "parentId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "scope",
            "type": {
              "kind": "ENUM",
              "name": "ScopeEnum",
              "ofType": null
            }
          },
          {
            "name": "shuttlesFrom",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "MessageEntry",
        "fields": [
          {
            "name": "include",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "kind",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "matchQuality",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "matchScore",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Float",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "matchedBy",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "messageBody",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "messageHead",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "nItems",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "nameSlack",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "personId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "personName",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "plan",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "slackId",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "OBJECT",
        "name": "Mutation",
        "fields": [
          {
            "name": "addDrinkStroke",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "drinkId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "copyDayStarts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "fromDayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "toDayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "copyEvent",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "days",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "kind",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "project",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "sourceId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "withPeople",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "year",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createCalendarLink",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createDay",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Scheduledays",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "date",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "label",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "planning",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "createEvent",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "kind",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "project",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "year",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createGroup",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Groups",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createItem",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "chore",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "dayIds",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "Int",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              },
              {
                "name": "endTime",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "fromLocationId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "info",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "locationId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "needed",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "people",
                "type": {
                  "kind": "LIST",
                  "ofType": {
                    "kind": "NON_NULL",
                    "ofType": {
                      "name": "ItemPerson",
                      "kind": "INPUT_OBJECT",
                      "ofType": null
                    }
                  }
                }
              },
              {
                "name": "shuttleDetail",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "teamInfo",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "time",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "timeNote",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "title",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "vehicleId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "createLocation",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Locations",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "address",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "lat",
                "type": {
                  "kind": "SCALAR",
                  "name": "Float",
                  "ofType": null
                }
              },
              {
                "name": "lng",
                "type": {
                  "kind": "SCALAR",
                  "name": "Float",
                  "ofType": null
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createPerson",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "People",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "email",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "noDriving",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "createRole",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Roles",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "permissions",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "String",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              }
            ]
          },
          {
            "name": "createRoleAssignment",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Roleassignments",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "editionId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "email",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "roleId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createRoleAssignments",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "editionId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "emails",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "String",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              },
              {
                "name": "roleId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "createVehicle",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "availableFrom",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "availableUntil",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "icon",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "plate",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "seats",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteCalendarLink",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteDay",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteDrink",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteEvent",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteGroup",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteItem",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "all",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteLocation",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deletePerson",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteRole",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteRoleAssignment",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "deleteVehicle",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "importFromSlack",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "channel",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "groupId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "slackIds",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "String",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              }
            ]
          },
          {
            "name": "importMasterplan",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "payload",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "JSON",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "mergePerson",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "intoId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "muteWarning",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "key",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "muted",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "refreshSlack",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "SlackStatus",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "workspace",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "removeDrinkStroke",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "renameGroup",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "restoreFromTrash",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "revertHistory",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "saveDrink",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "available",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "free",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "priceCents",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "sendMessages",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "entries",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "SendEntry",
                        "kind": "INPUT_OBJECT",
                        "ofType": null
                      }
                    }
                  }
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "test",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "workspace",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "sendShuttleAlertTest",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "sendShuttleTest",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "kind",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setAiConnectionBlocked",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "blocked",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setAssignment",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "assigned",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "driver",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setDayPlanning",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "planning",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setDayStarts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "locationId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "personIds",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "Int",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              }
            ]
          },
          {
            "name": "setDrinksClosed",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "closed",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setGroupMember",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "groupId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "member",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setGroupScope",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "scope",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setLocationParent",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "parentId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "setLocationScope",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "scope",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setPersonSlack",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "slackId",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "workspace",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "setPresences",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personIds",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "Int",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              },
              {
                "name": "presences",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "JSON",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleAlertChannel",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "channel",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleArrived",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "arrived",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleDelay",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "minutes",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleDeparted",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "departed",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleLateMinutes",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "minutes",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleMissed",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "missed",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttlePassenger",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "assigned",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Boolean",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "setShuttleSlack",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "leadMinutes",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "mode",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "splitTrip",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "parts",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "SplitPartInput",
                        "kind": "INPUT_OBJECT",
                        "ofType": null
                      }
                    }
                  }
                }
              }
            ]
          },
          {
            "name": "syncSplit",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "endShift",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "fields",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "String",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              },
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "shift",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "updateDay",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "date",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "label",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "updateEvent",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "kind",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "project",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "year",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "updateItem",
            "type": {
              "kind": "SCALAR",
              "name": "JSON",
              "ofType": null
            },
            "args": [
              {
                "name": "base",
                "type": {
                  "kind": "SCALAR",
                  "name": "JSON",
                  "ofType": null
                }
              },
              {
                "name": "chore",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "endTime",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "fromLocationId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "info",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "locationId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "needed",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "people",
                "type": {
                  "kind": "LIST",
                  "ofType": {
                    "kind": "NON_NULL",
                    "ofType": {
                      "name": "ItemPerson",
                      "kind": "INPUT_OBJECT",
                      "ofType": null
                    }
                  }
                }
              },
              {
                "name": "shuttleDetail",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "teamInfo",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "time",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "timeNote",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "title",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "vehicleId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "updateLocation",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "address",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "lat",
                "type": {
                  "kind": "SCALAR",
                  "name": "Float",
                  "ofType": null
                }
              },
              {
                "name": "lng",
                "type": {
                  "kind": "SCALAR",
                  "name": "Float",
                  "ofType": null
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "updatePerson",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "email",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "noDriving",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "updateRole",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "permissions",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "kind": "LIST",
                    "ofType": {
                      "kind": "NON_NULL",
                      "ofType": {
                        "name": "String",
                        "kind": "SCALAR",
                        "ofType": null
                      }
                    }
                  }
                }
              }
            ]
          },
          {
            "name": "updateVehicle",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "availableFrom",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "availableUntil",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "icon",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "name",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "plate",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "seats",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          }
        ],
        "interfaces": []
      },
      {
        "kind": "OBJECT",
        "name": "Mutedwarnings",
        "fields": [
          {
            "name": "event",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "eventId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "key",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "mutedAt",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "DateTime",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "mutedBy",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "MutedwarningsOrderInputArgument",
        "inputFields": [
          {
            "name": "eventId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "key",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "mutedAt",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "mutedBy",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "MutedwarningsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "MutedwarningsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "MutedwarningsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "MutedwarningsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "event",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "key",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "mutedAt",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateTimeWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "mutedBy",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "People",
        "fields": [
          {
            "name": "alias",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "assignments",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleassignments",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleassignmentsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleassignmentsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "dayStarts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Persondaystarts",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PersondaystartsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PersondaystartsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "edition",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Editions",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "editionId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "email",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "memberships",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Groupmembers",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupmembersOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "GroupmembersWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "name",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "noDriving",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "presences",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "slackId",
            "type": {
              "kind": "SCALAR",
              "name": "ID",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "slackWorkspace",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "PeopleOrderInputArgument",
        "inputFields": [
          {
            "name": "editionId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "email",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "noDriving",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "presences",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "slackId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "slackWorkspace",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "PeopleWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "PeopleWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PeopleWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "PeopleWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "assignments",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleassignmentsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "dayStarts",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PersondaystartsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "edition",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EditionsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "editionId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "email",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "memberships",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "GroupmembersWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "noDriving",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "presences",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "JSONWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "slackId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IDWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "slackWorkspace",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "PersonName"
      },
      {
        "kind": "OBJECT",
        "name": "Persondaystarts",
        "fields": [
          {
            "name": "day",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Scheduledays",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduledaysOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduledaysWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "dayId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "location",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Locations",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "locationId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "person",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "People",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "personId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "PersondaystartsOrderInputArgument",
        "inputFields": [
          {
            "name": "dayId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "locationId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "PersondaystartsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "PersondaystartsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PersondaystartsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "PersondaystartsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "day",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduledaysWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "dayId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "location",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "locationId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "person",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PeopleWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "PhoneNumber"
      },
      {
        "kind": "ENUM",
        "name": "ProjectEnum",
        "enumValues": [
          {
            "name": "dmun"
          },
          {
            "name": "munbw"
          },
          {
            "name": "munsh"
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Query",
        "fields": [
          {
            "name": "aiCalls",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "all",
                "type": {
                  "kind": "SCALAR",
                  "name": "Boolean",
                  "ofType": null
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "aiConnections",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "assignmentCounts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "buildMessages",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "MessageEntry",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "changesSince",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              },
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "workspace",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "chores",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "dayStarts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Persondaystarts",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "days",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduledays",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "drinkList",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "drivingRoute",
            "type": {
              "kind": "SCALAR",
              "name": "JSON",
              "ofType": null
            },
            "args": [
              {
                "name": "fromLat",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Float",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "fromLng",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Float",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "toLat",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Float",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "toLng",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Float",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "edition",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Editions",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "ID",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "editions",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Editions",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "events",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Events",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": []
          },
          {
            "name": "geocode",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "GeocodeResult",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "q",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "globalAdmins",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            },
            "args": []
          },
          {
            "name": "groups",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Groups",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "history",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "kind",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "items",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleitems",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "lagebild",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "minutes",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "today",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "locations",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Locations",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "myDrinks",
            "type": {
              "kind": "SCALAR",
              "name": "JSON",
              "ofType": null
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "mySchedule",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "outdatedPlans",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "people",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "People",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "personSchedule",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "personId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "roleAssignments",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Roleassignments",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": []
          },
          {
            "name": "roles",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Roles",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": []
          },
          {
            "name": "sendChecks",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "dayId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "shuttlePeople",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "slackChannels",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "slackImportPreview",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "channel",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              },
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "slackStatus",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "SlackStatus",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "workspace",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "slackUsers",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "SlackUser",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "workspace",
                "type": {
                  "kind": "SCALAR",
                  "name": "String",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "transferDraft",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "itemId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "trash",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "vehicleTrips",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "JSON",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "vehicles",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Vehicles",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "eventId",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          }
        ],
        "interfaces": []
      },
      {
        "kind": "OBJECT",
        "name": "Roleassignments",
        "fields": [
          {
            "name": "edition",
            "type": {
              "kind": "OBJECT",
              "name": "Editions",
              "ofType": null
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "editionId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "email",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "role",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Roles",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "RolesOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "RolesWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "roleId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "RoleassignmentsOrderInputArgument",
        "inputFields": [
          {
            "name": "editionId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "email",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "roleId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "RoleassignmentsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "RoleassignmentsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "RoleassignmentsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "RoleassignmentsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "edition",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EditionsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "editionId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "email",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "role",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "RolesWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "roleId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Roles",
        "fields": [
          {
            "name": "assignments",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Roleassignments",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "RoleassignmentsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "RoleassignmentsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "name",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "permissions",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "String",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "RolesOrderInputArgument",
        "inputFields": [
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "permissions",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "RolesWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "RolesWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "RolesWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "RolesWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "assignments",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "RoleassignmentsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "permissions",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringArrayWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Scheduleassignments",
        "fields": [
          {
            "name": "addedLive",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "driver",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "item",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Scheduleitems",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "itemId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "missed",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "person",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "People",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PeopleWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "personId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "responsible",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ScheduleassignmentsOrderInputArgument",
        "inputFields": [
          {
            "name": "addedLive",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "driver",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "itemId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "missed",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "responsible",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ScheduleassignmentsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ScheduleassignmentsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleassignmentsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ScheduleassignmentsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "addedLive",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "driver",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "item",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "itemId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "missed",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "person",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PeopleWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "responsible",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Scheduledays",
        "fields": [
          {
            "name": "date",
            "type": {
              "kind": "SCALAR",
              "name": "Date",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "event",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "eventId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "items",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleitems",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "label",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "planning",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "sortOrder",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "starts",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Persondaystarts",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PersondaystartsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "PersondaystartsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ScheduledaysOrderInputArgument",
        "inputFields": [
          {
            "name": "date",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "label",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "planning",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "sortOrder",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ScheduledaysWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ScheduledaysWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduledaysWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ScheduledaysWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "date",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "event",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "items",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "label",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "planning",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "sortOrder",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "starts",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "PersondaystartsWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Scheduleitems",
        "fields": [
          {
            "name": "arrivedAt",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "arrivedBy",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "assignments",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleassignments",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleassignmentsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleassignmentsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "chore",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "day",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Scheduledays",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduledaysOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduledaysWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "dayId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "delayMinutes",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "departedAt",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "departedBy",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "endTime",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "event",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "eventId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "fromLocation",
            "type": {
              "kind": "OBJECT",
              "name": "Locations",
              "ofType": null
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "fromLocationId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "info",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "location",
            "type": {
              "kind": "OBJECT",
              "name": "Locations",
              "ofType": null
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "LocationsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "locationId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "needed",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "shuttleDetail",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "ShuttledetailEnum",
                "kind": "ENUM",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "sortOrder",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "splitId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "teamInfo",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "time",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "timeNote",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "title",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "updatedAt",
            "type": {
              "kind": "SCALAR",
              "name": "DateTime",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "updatedBy",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "vehicle",
            "type": {
              "kind": "OBJECT",
              "name": "Vehicles",
              "ofType": null
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "VehiclesOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "VehiclesWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "vehicleId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ScheduleitemsOrderInputArgument",
        "inputFields": [
          {
            "name": "arrivedAt",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "arrivedBy",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "chore",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "dayId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "delayMinutes",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "departedAt",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "departedBy",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "endTime",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "fromLocationId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "info",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "locationId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "needed",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "shuttleDetail",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "sortOrder",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "splitId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "teamInfo",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "time",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "timeNote",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "title",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "updatedAt",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "updatedBy",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "vehicleId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "ScheduleitemsWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ScheduleitemsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "ScheduleitemsWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrivedAt",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateTimeWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "arrivedBy",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "assignments",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleassignmentsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "chore",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "day",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduledaysWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "dayId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "delayMinutes",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "departedAt",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateTimeWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "departedBy",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "endTime",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "event",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "fromLocation",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "fromLocationId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "info",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "location",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "LocationsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "locationId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "needed",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "shuttleDetail",
            "type": {
              "kind": "ENUM",
              "name": "ShuttledetailEnum",
              "ofType": null
            }
          },
          {
            "name": "sortOrder",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "splitId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "teamInfo",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "BooleanWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "time",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "timeNote",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "title",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "updatedAt",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "DateTimeWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "updatedBy",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "vehicle",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "VehiclesWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "vehicleId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "ENUM",
        "name": "ScopeEnum",
        "enumValues": [
          {
            "name": "event"
          },
          {
            "name": "project"
          },
          {
            "name": "year"
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "SendEntry",
        "inputFields": [
          {
            "name": "confirmed",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "personId",
            "type": {
              "kind": "SCALAR",
              "name": "Int",
              "ofType": null
            }
          },
          {
            "name": "plan",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "recipient",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            }
          },
          {
            "name": "slackId",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "text",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            }
          }
        ]
      },
      {
        "kind": "ENUM",
        "name": "ShuttledetailEnum",
        "enumValues": [
          {
            "name": "all"
          },
          {
            "name": "driver"
          },
          {
            "name": "line"
          },
          {
            "name": "roles"
          }
        ]
      },
      {
        "kind": "ENUM",
        "name": "ShuttleslackEnum",
        "enumValues": [
          {
            "name": "live"
          },
          {
            "name": "off"
          },
          {
            "name": "test"
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "SlackStatus",
        "fields": [
          {
            "name": "age",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "connected",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "team",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "user",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "workspace",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "OBJECT",
        "name": "SlackUser",
        "fields": [
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "label",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "realName",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "ENUM",
        "name": "SortingParameter",
        "enumValues": [
          {
            "name": "asc"
          },
          {
            "name": "desc"
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "SplitPartInput",
        "inputFields": [
          {
            "name": "driverIds",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            }
          },
          {
            "name": "personIds",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Int",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            }
          },
          {
            "name": "vehicleId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            }
          }
        ]
      },
      {
        "kind": "SCALAR",
        "name": "String"
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "StringArrayWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "StringArrayWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringArrayWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "StringArrayWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "kind": "LIST",
                  "ofType": {
                    "kind": "NON_NULL",
                    "ofType": {
                      "name": "String",
                      "kind": "SCALAR",
                      "ofType": null
                    }
                  }
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "kind": "LIST",
                  "ofType": {
                    "kind": "NON_NULL",
                    "ofType": {
                      "name": "String",
                      "kind": "SCALAR",
                      "ofType": null
                    }
                  }
                }
              }
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "StringWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "StringWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "StringWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContained",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayContains",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "arrayOverlaps",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "eq",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "gt",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "gte",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "ilike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "in",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "isNotNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "isNull",
            "type": {
              "kind": "SCALAR",
              "name": "Boolean",
              "ofType": null
            }
          },
          {
            "name": "like",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "lt",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "lte",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "ne",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "notIlike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          },
          {
            "name": "notIn",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "String",
                  "kind": "SCALAR",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "notLike",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "OBJECT",
        "name": "Subscription",
        "fields": [
          {
            "name": "dataChanged",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Boolean",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "edition",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Editions",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "id",
                "type": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "ID",
                    "kind": "SCALAR",
                    "ofType": null
                  }
                }
              }
            ]
          },
          {
            "name": "editions",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Editions",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EditionsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          }
        ],
        "interfaces": []
      },
      {
        "kind": "OBJECT",
        "name": "Vehicles",
        "fields": [
          {
            "name": "availableFrom",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "availableUntil",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "event",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Events",
                "kind": "OBJECT",
                "ofType": null
              }
            },
            "args": [
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "EventsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "eventId",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "icon",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "id",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "items",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "kind": "LIST",
                "ofType": {
                  "kind": "NON_NULL",
                  "ofType": {
                    "name": "Scheduleitems",
                    "kind": "OBJECT",
                    "ofType": null
                  }
                }
              }
            },
            "args": [
              {
                "name": "limit",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "offset",
                "type": {
                  "kind": "SCALAR",
                  "name": "Int",
                  "ofType": null
                }
              },
              {
                "name": "orderBy",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsOrderInputArgument",
                  "ofType": null
                }
              },
              {
                "name": "where",
                "type": {
                  "kind": "INPUT_OBJECT",
                  "name": "ScheduleitemsWhereInputArgument",
                  "ofType": null
                }
              }
            ]
          },
          {
            "name": "name",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "String",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          },
          {
            "name": "plate",
            "type": {
              "kind": "SCALAR",
              "name": "String",
              "ofType": null
            },
            "args": []
          },
          {
            "name": "seats",
            "type": {
              "kind": "NON_NULL",
              "ofType": {
                "name": "Int",
                "kind": "SCALAR",
                "ofType": null
              }
            },
            "args": []
          }
        ],
        "interfaces": []
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "VehiclesOrderInputArgument",
        "inputFields": [
          {
            "name": "availableFrom",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "availableUntil",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "icon",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "plate",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          },
          {
            "name": "seats",
            "type": {
              "kind": "ENUM",
              "name": "SortingParameter",
              "ofType": null
            }
          }
        ]
      },
      {
        "kind": "INPUT_OBJECT",
        "name": "VehiclesWhereInputArgument",
        "inputFields": [
          {
            "name": "AND",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "VehiclesWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "NOT",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "VehiclesWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "OR",
            "type": {
              "kind": "LIST",
              "ofType": {
                "kind": "NON_NULL",
                "ofType": {
                  "name": "VehiclesWhereInputArgument",
                  "kind": "INPUT_OBJECT",
                  "ofType": null
                }
              }
            }
          },
          {
            "name": "availableFrom",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "availableUntil",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "event",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "EventsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "eventId",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "icon",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "id",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "items",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "ScheduleitemsWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "name",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "plate",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "StringWhereInputArgument",
              "ofType": null
            }
          },
          {
            "name": "seats",
            "type": {
              "kind": "INPUT_OBJECT",
              "name": "IntWhereInputArgument",
              "ofType": null
            }
          }
        ]
      }
    ],
    "directives": []
  }
} as IntrospectionQuery;
